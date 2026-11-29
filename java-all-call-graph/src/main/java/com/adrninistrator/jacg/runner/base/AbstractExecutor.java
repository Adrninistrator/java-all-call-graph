package com.adrninistrator.jacg.runner.base;

import com.adrninistrator.jacg.common.JACGConstants;
import com.adrninistrator.jacg.conf.ConfigureWrapper;
import com.adrninistrator.jacg.conf.enums.ConfigKeyEnum;
import com.adrninistrator.jacg.conf.enums.ConfigCompatKeyEnum;
import com.adrninistrator.javacg2.exceptions.JavaCG2RuntimeException;
import com.adrninistrator.javacg2.thread.ThreadFactory4TPE;
import com.adrninistrator.javacg2.util.JavaCG2ThreadUtil;
import com.adrninistrator.texttoexcel.entry.TextToExcelEntry;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.File;
import java.nio.charset.Charset;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Paths;
import java.util.List;
import java.util.concurrent.LinkedBlockingQueue;
import java.util.concurrent.ThreadPoolExecutor;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * @author adrninistrator
 * @date 2024/7/12
 * @description: 通过线程池执行任务的基类
 */
public abstract class AbstractExecutor {
    private static final Logger logger = LoggerFactory.getLogger(AbstractExecutor.class);

    protected final String currentSimpleClassName = this.getClass().getSimpleName();

    // 当前的输出目录
    protected String currentOutputDirPath;

    // 配置参数包装类
    protected ConfigureWrapper configureWrapper;

    protected ThreadFactory4TPE threadFactory4TPE;

    protected ThreadPoolExecutor threadPoolExecutor;

    // 任务队列最大长度
    protected int taskQueueMaxSize;

    // 正在执行的任务数量
    protected AtomicInteger runningTaskNum;

    private Integer excelWidthPx;

    // 是否将文本结果文件转换为Excel（compat.output.excel，默认true；构造时读取，避免在工作线程重复获取配置）
    private boolean outputExcel = true;

    public AbstractExecutor(ConfigureWrapper configureWrapper) {
        this.configureWrapper = configureWrapper;
        if (needGenerateExcel()) {
            excelWidthPx = configureWrapper.getMainConfig(ConfigKeyEnum.CKE_TEXT_TO_EXCEL_WIDTH_PX);
            Boolean outputExcelConfig = configureWrapper.getMainConfig(ConfigCompatKeyEnum.CKE_COMPAT_OUTPUT_EXCEL);
            outputExcel = outputExcelConfig == null || outputExcelConfig;
        }
    }

    /**
     * 是否需要生成excel文件
     *
     * @return
     */
    protected boolean needGenerateExcel() {
        return false;
    }

    /**
     * 创建线程池
     *
     * @param taskNum 任务数量，非空时尝试根据任务数量调中实际创建的线程数
     */
    protected void createThreadPoolExecutor(Integer taskNum) {
        int threadNum = configureWrapper.getMainConfig(ConfigKeyEnum.CKE_THREAD_NUM);
        if (taskNum != null && taskNum < threadNum) {
            // 任务数量比配置文件中指定的线程数少，则调小实际创建的线程数
            threadNum = taskNum;
        }

        // 任务队列最大长度，设置为线程数2倍
        taskQueueMaxSize = threadNum * 2;
        logger.info("任务数量 {} 创建的线程池线程数 {}", (taskNum == null ? "-" : taskNum), threadNum);
        threadFactory4TPE = new ThreadFactory4TPE(JACGConstants.THREAD_NAME_PREFIX_WORKER, false);
        threadPoolExecutor = new ThreadPoolExecutor(threadNum, threadNum, 10L, TimeUnit.SECONDS,
                new LinkedBlockingQueue<>(taskQueueMaxSize), threadFactory4TPE);
        runningTaskNum = new AtomicInteger(0);
    }

    // 等待直到任务执行完毕
    protected void wait4TPEDone() {
        JavaCG2ThreadUtil.wait4TPEDone(currentSimpleClassName, threadPoolExecutor, runningTaskNum);
    }

    /**
     * 使用线程池执行任务
     *
     * @param runnable
     */
    public void executeByTPE(Runnable runnable) {
        JavaCG2ThreadUtil.executeByTPE(currentSimpleClassName, threadPoolExecutor, runningTaskNum, runnable);
    }

    // 等待直到允许任务执行
    protected void wait4TPEAllowExecute() {
        JavaCG2ThreadUtil.wait4TPEAllowExecute(currentSimpleClassName, threadPoolExecutor, taskQueueMaxSize);
    }

    // 关闭并等待线程池
    protected void shutdownAndWaitTPE() {
        threadPoolExecutor.shutdown();
        try {
            boolean result = threadPoolExecutor.awaitTermination(30, TimeUnit.SECONDS);
            logger.info("{} 等待线程池结束结果 {}", currentSimpleClassName, result);
        } catch (InterruptedException e) {
            logger.error("error ", e);
            Thread.currentThread().interrupt();
        }
    }

    /**
     * 根据文本文件生成Excel文件
     *
     * @param textFilePath
     * @return
     */
    public boolean textFileToExcel(String textFilePath) {
        if (!outputExcel) {
            logger.info("{}，跳过文本文件转Excel {}", ConfigCompatKeyEnum.CKE_COMPAT_OUTPUT_EXCEL.genConfigUsage(), textFilePath);
            return true;
        }
        if (excelWidthPx == null) {
            throw new JavaCG2RuntimeException("当前类初始化时未获取生成excel文件宽度像素参数 " + currentSimpleClassName);
        }

        if (StandardCharsets.UTF_8.equals(Charset.defaultCharset())) {
            // 平台默认字符集为UTF-8时直接转换
            return new TextToExcelEntry(textFilePath, excelWidthPx, true).convertTextToExcel();
        }

        /*
            java-text-to-excel组件使用FileReader（平台默认字符集）读取文件，本项目生成的文本文件固定为UTF-8，
            平台默认字符集不是UTF-8时（如中文Windows为GBK）直接转换会导致Excel内容乱码，
            因此先将文件内容转码为平台默认字符集的临时文件再执行转换
         */
        String tmpFilePath = textFilePath + ".tmp4excel." + System.currentTimeMillis() + "." + Thread.currentThread().getId();
        try {
            List<String> lines = Files.readAllLines(Paths.get(textFilePath), StandardCharsets.UTF_8);
            Files.write(Paths.get(tmpFilePath), lines, Charset.defaultCharset());

            TextToExcelEntry textToExcelEntry = new TextToExcelEntry(tmpFilePath, excelWidthPx, true);
            // 显式指定输出文件路径，避免使用临时文件名
            textToExcelEntry.setOutputExcelPath(textFilePath + "_" + System.currentTimeMillis() + ".xlsx");
            return textToExcelEntry.convertTextToExcel();
        } catch (Exception e) {
            logger.error("转换Excel文件时出现异常 {} ", textFilePath, e);
            return false;
        } finally {
            new File(tmpFilePath).delete();
        }
    }

    public String getCurrentOutputDirPath() {
        return currentOutputDirPath;
    }

    public void setCurrentOutputDirPath(String currentOutputDirPath) {
        this.currentOutputDirPath = currentOutputDirPath;
    }
}
