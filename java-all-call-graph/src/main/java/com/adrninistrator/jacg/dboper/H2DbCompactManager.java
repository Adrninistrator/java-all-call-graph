package com.adrninistrator.jacg.dboper;

import com.adrninistrator.jacg.common.JACGConstants;
import org.apache.commons.lang3.StringUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.File;
import java.io.IOException;
import java.sql.Connection;
import java.sql.DriverManager;
import java.sql.Statement;
import java.util.HashMap;
import java.util.Map;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.ThreadFactory;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * H2文件数据库异步收缩管理（兼顾速度与磁盘占用）
 * <p>
 * 背景：H2 MVStore 写入过程中产生的旧版本页/空闲页不会即时回收，大批量写库后文件体积可达实际数据的约5倍
 * （2026-10-14 实测：focused 库文件 4716MB 仅含表数据 953MB，执行 SHUTDOWN COMPACT 后降至 575MB，-87%）。
 * <p>
 * 机制：在数据库操作对象真关闭（引用计数归零）后，由后台单线程异步执行 SHUTDOWN COMPACT，任务执行方不等待，
 * 写库速度不受影响，磁盘占用在后台下降。
 * <p>
 * 并发协调（防止收缩与数据库重新打开互相破坏——同JVM内H2共享数据库实例，SHUTDOWN会关闭全部连接）：
 * - 打开数据库前（DbOperator初始化）调用 {@link #beforeOpen(String)}：取消已调度未开始的收缩；若收缩正在执行则等待其完成
 * - 收缩任务启动前在锁内复查：已被取消或数据库被重新打开时跳过执行
 * - 打开计数由 {@link #beforeOpen(String)} / {@link #afterClose(String)} 对称维护
 * <p>
 * JVM退出保护：收缩会重写mv.db文件，中断有损坏风险——守护线程执行 + JVM退出钩子等待正在执行的收缩完成（有上限）
 * <p>
 * 仅对满足以下条件的数据库触发：H2文件库、非只读、本次执行过写操作、文件大小超过阈值、配置开关开启
 * （配置开关 db.h2.compact，默认true，见 ConfigDbKeyEnum.CDKE_DB_H2_COMPACT）
 *
 * @author adrninistrator
 * @date 2026/10/16
 */
public final class H2DbCompactManager {

    private static final Logger logger = LoggerFactory.getLogger(H2DbCompactManager.class);

    // 收缩状态：0=已调度未执行，1=执行中，2=已结束（完成/取消/跳过）
    private static final int STATUS_SCHEDULED = 0;
    private static final int STATUS_RUNNING = 1;
    private static final int STATUS_FINISHED = 2;

    // 全局锁：所有状态转换与计数变更都在锁内进行（收缩的实际执行在锁外）
    private static final Object LOCK = new Object();

    // 数据库文件路径（规范化） -> 打开计数
    private static final Map<String, AtomicInteger> OPEN_COUNT_MAP = new HashMap<>();

    // 数据库文件路径（规范化） -> 收缩状态（仅SCHEDULED/RUNNING的记录在Map中）
    private static final Map<String, Integer> COMPACT_STATUS_MAP = new HashMap<>();

    // 收缩等待数据库重新打开的最大等待时间（毫秒）——非final，允许测试注入短超时
    private static volatile long WAIT_RUNNING_TIMEOUT_MILLIS = 10 * 60 * 1000L;

    // JVM退出钩子等待收缩完成的最大时间（毫秒）
    private static final long EXIT_WAIT_TIMEOUT_MILLIS = 15 * 60 * 1000L;

    // 后台单线程执行器（守护线程，JVM退出时未开始的任务直接丢弃——无害；正在执行的任务由退出钩子等待完成）
    private static final ExecutorService COMPACT_EXECUTOR = Executors.newSingleThreadExecutor(new ThreadFactory() {
        @Override
        public Thread newThread(Runnable runnable) {
            Thread thread = new Thread(runnable, "jacg-h2-db-compact");
            thread.setDaemon(true);
            return thread;
        }
    });

    static {
        // JVM退出钩子：等待正在执行的收缩完成，避免文件重写被中断导致损坏
        Runtime.getRuntime().addShutdownHook(new Thread(H2DbCompactManager::waitAllOnJvmExit, "jacg-h2-db-compact-exit"));
    }

    private H2DbCompactManager() {
        throw new IllegalStateException("illegal");
    }

    /**
     * 打开数据库前调用（DbOperator初始化H2数据源之前）
     * 取消已调度未开始的收缩（数据库将被重新打开，本次收缩跳过）；若收缩正在执行则等待其完成
     *
     * @param dbFilePath H2数据库文件路径
     */
    public static void beforeOpen(String dbFilePath) {
        final String key = normalizeDbFilePath(dbFilePath);
        if (key == null) {
            return;
        }
        Integer status;
        synchronized (LOCK) {
            AtomicInteger openCount = OPEN_COUNT_MAP.computeIfAbsent(key, k -> new AtomicInteger(0));
            openCount.incrementAndGet();
            status = COMPACT_STATUS_MAP.get(key);
            if (status != null && status == STATUS_SCHEDULED) {
                // 已调度未执行的收缩，取消（数据库将被重新打开）
                COMPACT_STATUS_MAP.remove(key);
                status = STATUS_FINISHED;
                logger.info("H2数据库将被重新打开，取消已调度的收缩 {}", dbFilePath);
            }
        }
        if (status != null && status == STATUS_RUNNING) {
            // 收缩正在执行，等待完成（SHUTDOWN COMPACT会关闭同JVM内全部连接，不能与打开并发）
            awaitRunningFinish(key);
        }
    }

    /**
     * 数据库真关闭后调用（DbOperator引用计数归零、数据源关闭之后）
     * 维护打开计数，供收缩任务启动前复查
     *
     * @param dbFilePath H2数据库文件路径
     */
    public static void afterClose(String dbFilePath) {
        String key = normalizeDbFilePath(dbFilePath);
        if (key == null) {
            return;
        }
        synchronized (LOCK) {
            AtomicInteger openCount = OPEN_COUNT_MAP.get(key);
            if (openCount == null || openCount.decrementAndGet() <= 0) {
                OPEN_COUNT_MAP.remove(key);
            }
        }
    }

    /**
     * 调度异步收缩（在数据库真关闭后调用）
     * 文件大小不超过阈值时跳过（小文件收缩收益可忽略）
     *
     * @param dbFilePath H2数据库文件路径
     */
    public static void scheduleCompact(String dbFilePath) {
        String key = normalizeDbFilePath(dbFilePath);
        if (key == null) {
            return;
        }
        File dbFile = new File(dbFilePath + ".mv.db");
        if (!dbFile.exists() || dbFile.length() < JACGConstants.H2_COMPACT_MIN_FILE_SIZE) {
            logger.info("H2数据库文件不满足收缩条件（不存在或大小低于阈值 {} MB），跳过收缩 {}", JACGConstants.H2_COMPACT_MIN_FILE_SIZE / 1024 / 1024, dbFilePath);
            return;
        }
        synchronized (LOCK) {
            if (COMPACT_STATUS_MAP.containsKey(key)) {
                // 已有调度中或执行中的收缩
                return;
            }
            COMPACT_STATUS_MAP.put(key, STATUS_SCHEDULED);
        }
        logger.info("H2数据库异步收缩已调度 {} 当前文件大小 {} MB", dbFilePath, dbFile.length() / 1024 / 1024);
        COMPACT_EXECUTOR.submit(() -> runCompact(dbFilePath, key));
    }

    /**
     * 等待指定数据库的收缩结束（包括排队中与执行中的，用于测试与显式等待场景）
     *
     * @param dbFilePath     H2数据库文件路径
     * @param timeoutMillis  最大等待时间（毫秒）
     * @return true: 无收缩或已结束 false: 等待超时仍有收缩在排队或执行
     */
    public static boolean waitFinish(String dbFilePath, long timeoutMillis) {
        String key = normalizeDbFilePath(dbFilePath);
        if (key == null) {
            return true;
        }
        synchronized (LOCK) {
            long deadline = System.currentTimeMillis() + timeoutMillis;
            // Map中仅保留排队中（SCHEDULED）与执行中（RUNNING）的记录，结束时会被移除
            while (COMPACT_STATUS_MAP.containsKey(key)) {
                long remaining = deadline - System.currentTimeMillis();
                if (remaining <= 0) {
                    return false;
                }
                try {
                    LOCK.wait(remaining);
                } catch (InterruptedException e) {
                    Thread.currentThread().interrupt();
                    return false;
                }
            }
            return true;
        }
    }

    // 执行收缩任务
    private static void runCompact(String dbFilePath, String key) {
        synchronized (LOCK) {
            Integer status = COMPACT_STATUS_MAP.get(key);
            if (status == null || status != STATUS_SCHEDULED) {
                // 已被取消（数据库被重新打开）
                return;
            }
            if (OPEN_COUNT_MAP.getOrDefault(key, new AtomicInteger(0)).get() > 0) {
                // 数据库已被重新打开，跳过本次收缩
                COMPACT_STATUS_MAP.remove(key);
                logger.info("H2数据库已被重新打开，跳过收缩 {}", dbFilePath);
                return;
            }
            COMPACT_STATUS_MAP.put(key, STATUS_RUNNING);
        }

        /*
            收缩执行与结果记录全部放在try中，状态清理放在finally中
            收缩过程若抛出Error级异常（如OOM，catch Exception接不住），任务死亡但状态若不清除会永久残留为RUNNING，
            之后同JVM内每个打开该数据库的调用都会等待超时（2026-10-17门禁套件实测：残留状态导致每个测试固定等待10分钟，套件整体慢5倍）
         */
        long startTime = System.currentTimeMillis();
        long sizeBefore;
        long sizeAfter;
        boolean success;
        try {
            sizeBefore = new File(dbFilePath + ".mv.db").length();
            success = doCompact(dbFilePath);
            sizeAfter = new File(dbFilePath + ".mv.db").length();
        } finally {
            // 无论收缩是否成功、是否抛出异常，都必须清理状态并唤醒等待者
            synchronized (LOCK) {
                COMPACT_STATUS_MAP.remove(key);
                LOCK.notifyAll();
            }
        }
        if (success) {
            logger.info("H2数据库异步收缩完成 {} {} MB -> {} MB（-{}%，耗时 {} ms）",
                    dbFilePath, sizeBefore / 1024 / 1024, sizeAfter / 1024 / 1024,
                    (sizeBefore - sizeAfter) * 100 / Math.max(1, sizeBefore), System.currentTimeMillis() - startTime);
        }
    }

    // 连接数据库执行SHUTDOWN COMPACT
    private static boolean doCompact(String dbFilePath) {
        String url = JACGConstants.H2_PROTOCOL + dbFilePath +
                ";MODE=MySQL;DATABASE_TO_LOWER=TRUE;CASE_INSENSITIVE_IDENTIFIERS=TRUE";
        try (Connection connection = DriverManager.getConnection(url, "", "")) {
            try (Statement statement = connection.createStatement()) {
                statement.execute("SHUTDOWN COMPACT");
                return true;
            }
        } catch (Throwable e) {
            // SHUTDOWN执行后连接会被关闭，部分异常属预期；无法完成时仅记录，不影响主流程
            // 捕获Throwable而非Exception：Error级异常（如OOM）也需要被捕获返回，避免任务异常终止导致状态残留
            if (StringUtils.containsIgnoreCase(String.valueOf(e.getMessage()), "shutdown")) {
                return true;
            }
            logger.error("H2数据库收缩执行失败 {}", dbFilePath, e);
            return false;
        }
    }

    // 等待正在执行的收缩完成（数据库打开前调用）
    private static void awaitRunningFinish(String key) {
        synchronized (LOCK) {
            long deadline = System.currentTimeMillis() + WAIT_RUNNING_TIMEOUT_MILLIS;
            /*
                循环条件必须在每次唤醒后从Map重新读取（不能缓存局部变量）
                收缩完成/终止时finally块会清除状态并notifyAll——若使用缓存的局部变量，
                线程被唤醒后仍看到旧的RUNNING值继续等待，直到超时才返回（每用例固定等待10分钟的根因）
             */
            while (COMPACT_STATUS_MAP.get(key) != null && COMPACT_STATUS_MAP.get(key) == STATUS_RUNNING) {
                long remaining = deadline - System.currentTimeMillis();
                if (remaining <= 0) {
                    /*
                        等待超时：收缩任务大概率已异常终止但状态残留（正常收缩远短于超时时间）
                        清除残留状态并唤醒其他等待者，避免同JVM内后续每次打开都重复等待超时（级联等待）
                     */
                    logger.error("等待H2数据库收缩完成超时，清除状态后继续打开数据库（收缩任务可能已异常终止）");
                    COMPACT_STATUS_MAP.remove(key);
                    LOCK.notifyAll();
                    return;
                }
                try {
                    LOCK.wait(remaining);
                } catch (InterruptedException e) {
                    Thread.currentThread().interrupt();
                    return;
                }
            }
        }
    }

    // JVM退出钩子：等待所有正在执行的收缩完成
    private static void waitAllOnJvmExit() {
        synchronized (LOCK) {
            long deadline = System.currentTimeMillis() + EXIT_WAIT_TIMEOUT_MILLIS;
            while (System.currentTimeMillis() < deadline) {
                boolean runningExist = false;
                for (Integer status : COMPACT_STATUS_MAP.values()) {
                    if (status == STATUS_RUNNING) {
                        runningExist = true;
                        break;
                    }
                }
                if (!runningExist) {
                    return;
                }
                try {
                    LOCK.wait(5000);
                } catch (InterruptedException e) {
                    Thread.currentThread().interrupt();
                    return;
                }
            }
        }
    }

    // 规范化数据库文件路径作为Map的key（路径分隔符与大小写统一）
    private static String normalizeDbFilePath(String dbFilePath) {
        if (dbFilePath == null || dbFilePath.isEmpty()) {
            return null;
        }
        try {
            return new File(dbFilePath).getCanonicalPath().replace('\\', '/').toLowerCase();
        } catch (IOException e) {
            return new File(dbFilePath).getAbsolutePath().replace('\\', '/').toLowerCase();
        }
    }
}
