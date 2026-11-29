package com.adrninistrator.jacg.compatibility.nodb;

import com.adrninistrator.jacg.compatibility.CompatibilityPriorityEnum;
import com.adrninistrator.jacg.compatibility.ReachabilityColumnFormatter;
import com.adrninistrator.jacg.compatibility.handler.CalleeMethodCheckHandler;
import com.adrninistrator.jacg.compatibility.handler.FocusedReachabilityAnalyzer;
import com.adrninistrator.jacg.compatibility.handler.UsedOtherFieldCheckHandler;
import com.adrninistrator.jacg.compatibility.trace.ClassUpstreamTracer;
import com.adrninistrator.jacg.dto.compatibility.UsagePointReachability;
import com.adrninistrator.jacg.writer.WriterSupportHeader;
import com.adrninistrator.javacg2.common.enums.JavaCG2CallTypeEnum;
import org.apache.commons.io.IOUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.File;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.Deque;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.stream.Stream;

/**
 * 无主库兼容性检查结果文件输出。
 *
 * <p>与现有检查输出文件名/表头/列顺序一致；输入为解析产物，判定依赖 {@link CompatNoDbIndex}。
 */
public class CompatNoDbResultWriter {

    private static final Logger logger = LoggerFactory.getLogger(CompatNoDbResultWriter.class);

    private static final Set<String> EXISTS_CALL_TYPES = new HashSet<>(JavaCG2CallTypeEnum.getExistsInstructionList());

    public static final String FILE_NAME_BINARY_CONTRACT = "10.二进制契约不兼容.md";

    private final CompatNoDbIndex index;
    private final File parserOutputDir;
    private final File outputDir;
    // 可选：检查阶段合并构造的 MCP 查询索引（null 时不构建，查询索引后续按需单独扫描）
    private final CompatNoDbQueryIndex queryIndex;

    // 方法级调用点可达性缓存（callerFull → 判定文本）
    private final Map<String, String> methodReachabilityCache = new HashMap<>();
    // 结构化可达性结果缓存（callerFull → 终点/路径），供 b.2/c.2 路径列使用
    private final Map<String, UsagePointReachability> usagePointReachabilityCache = new HashMap<>();
    // 路径列判定器；queryIndex 为空（未构建查询索引）时不做结构化判定
    private final FocusedReachabilityAnalyzer reachabilityAnalyzer;

    private WriterSupportHeader b1All;
    private WriterSupportHeader b1Review;
    private WriterSupportHeader b1Empty;
    private WriterSupportHeader b2All;
    private WriterSupportHeader b2Review;
    private WriterSupportHeader b2Empty;
    private WriterSupportHeader b3All;
    private WriterSupportHeader b3Review;
    private WriterSupportHeader b3Empty;
    private WriterSupportHeader c1;
    private WriterSupportHeader c2;
    private WriterSupportHeader c3;

    // 字段级记录缓存（扫描结束后按字段所在类简单类名稳定排序输出，与主库检查顺序一致）
    private final List<String[]> c1Records = new ArrayList<>();
    private final List<String[]> c2Records = new ArrayList<>();
    private final List<String[]> c3Records = new ArrayList<>();

    public CompatNoDbResultWriter(CompatNoDbIndex index, File parserOutputDir, File outputDir) {
        this(index, parserOutputDir, outputDir, null);
    }

    /**
     * @param queryIndex 非空时在同一次 method_call 扫描中顺带构建 MCP 查询索引（检查+查询合并）
     */
    public CompatNoDbResultWriter(CompatNoDbIndex index, File parserOutputDir, File outputDir,
                                  CompatNoDbQueryIndex queryIndex) {
        this.index = index;
        this.parserOutputDir = parserOutputDir;
        this.outputDir = outputDir;
        this.queryIndex = queryIndex;
        if (queryIndex == null) {
            // 未构建查询索引时无法做结构化可达性判定（与原“调用点可达性”列的证据不足语义一致）
            this.reachabilityAnalyzer = null;
        } else {
            NoDbQueryReachabilityDataProvider dataProvider =
                    new NoDbQueryReachabilityDataProvider(index, queryIndex, parserOutputDir);
            this.reachabilityAnalyzer = new FocusedReachabilityAnalyzer(dataProvider, null,
                    ClassUpstreamTracer.DEFAULT_MAX_TRACE_DEPTH);
        }
    }

    public void write() throws Exception {
        if (!outputDir.isDirectory() && !outputDir.mkdirs()) {
            throw new IllegalStateException("创建结果目录失败: " + outputDir.getAbsolutePath());
        }
        try {
            initWriters();
            scanMethodCalls(new File(parserOutputDir, "method_call.txt"));
            scanFieldUsages(new File(parserOutputDir, "field_usage_other.txt"));
            flushFieldRecords();
            try {
                writeBinaryContractReport();
            } catch (Exception e) {
                // 契约提示失败不影响主检查结果
                logger.warn("二进制契约检查失败，跳过 10.二进制契约不兼容 输出", e);
            }
        } finally {
            closeWriters();
        }
    }

    private void initWriters() throws Exception {
        b1All = new WriterSupportHeader(file(CalleeMethodCheckHandler.FILE_NAME_CLASS_NOT_FOUND_ALL), CalleeMethodCheckHandler.FILE_HEADER);
        b1Review = new WriterSupportHeader(file(CalleeMethodCheckHandler.FILE_NAME_CLASS_NOT_FOUND_REVIEW), CalleeMethodCheckHandler.FILE_HEADER);
        b1Empty = new WriterSupportHeader(file(CalleeMethodCheckHandler.FILE_NAME_CLASS_NOT_FOUND_EMPTY_CHAIN), CalleeMethodCheckHandler.FILE_HEADER);
        b2All = new WriterSupportHeader(file(CalleeMethodCheckHandler.FILE_NAME_ALL), CalleeMethodCheckHandler.FILE_HEADER);
        b2Review = new WriterSupportHeader(file(CalleeMethodCheckHandler.FILE_NAME_REVIEW), CalleeMethodCheckHandler.FILE_HEADER);
        b2Empty = new WriterSupportHeader(file(CalleeMethodCheckHandler.FILE_NAME_EMPTY_CHAIN), CalleeMethodCheckHandler.FILE_HEADER);
        b3All = new WriterSupportHeader(file(CalleeMethodCheckHandler.FILE_NAME_COMPILER_PRODUCT_ALL), CalleeMethodCheckHandler.FILE_HEADER);
        b3Review = new WriterSupportHeader(file(CalleeMethodCheckHandler.FILE_NAME_COMPILER_PRODUCT_REVIEW), CalleeMethodCheckHandler.FILE_HEADER);
        b3Empty = new WriterSupportHeader(file(CalleeMethodCheckHandler.FILE_NAME_COMPILER_PRODUCT_EMPTY_CHAIN), CalleeMethodCheckHandler.FILE_HEADER);
        c1 = new WriterSupportHeader(file(UsedOtherFieldCheckHandler.FILE_NAME_CLASS_NOT_FOUND), UsedOtherFieldCheckHandler.FILE_HEADER);
        c2 = new WriterSupportHeader(file(UsedOtherFieldCheckHandler.FILE_NAME), UsedOtherFieldCheckHandler.FILE_HEADER);
        c3 = new WriterSupportHeader(file(UsedOtherFieldCheckHandler.FILE_NAME_COMPILER_PRODUCT), UsedOtherFieldCheckHandler.FILE_HEADER);
    }

    private String file(String name) {
        return new File(outputDir, name).getAbsolutePath();
    }

    private void scanMethodCalls(File file) throws Exception {
        try (Stream<String> lines = Files.lines(file.toPath(), StandardCharsets.UTF_8)) {
            lines.forEach(line -> {
                try {
                    handleMethodCallLine(line);
                } catch (Exception e) {
                    throw new RuntimeException(e);
                }
            });
        }
    }

    private void handleMethodCallLine(String line) throws Exception {
        String[] columns = line.split("\t", -1);
        if (columns.length < 9) {
            return;
        }
        String callerFull = columns[2];
        String calleeWithType = columns[3];
        int typeEnd = calleeWithType.indexOf(')');
        String callType = typeEnd > 1 ? calleeWithType.substring(1, typeEnd) : "";
        if (!EXISTS_CALL_TYPES.contains(callType)) {
            return;
        }
        String calleeFull = typeEnd >= 0 ? calleeWithType.substring(typeEnd + 1) : calleeWithType;
        String[] callerParsed = parseMethod(callerFull);
        String[] calleeParsed = parseMethod(calleeFull);
        if (callerParsed == null || calleeParsed == null) {
            return;
        }
        // 检查+查询合并：同一次扫描顺带记录 MCP 查询索引（含 EXISTS 指令过滤之外的调用行，与主库口径一致）
        // 索引已预先构建时不再重复写入（可达性列需要完整索引，调用方会先 build）
        if (queryIndex != null && !queryIndex.isBuilt()) {
            queryIndex.addCall(callerFull, callerParsed, calleeFull, calleeParsed, callType,
                    parseInt(columns[0]), parseInt(columns[4]),
                    columns.length > 7 ? columns[7] : "",
                    columns.length > 9 ? columns[9] : "",
                    columns.length > 5 ? columns[5] : "",
                    columns.length > 8 ? columns[8] : "");
        }
        String callerClass = callerParsed[0];
        String calleeClass = calleeParsed[0];
        String returnType = columns[8];
        if (!calleeParsed[1].startsWith("<") && (isParseIgnoreMethod(calleeParsed[1])
                || "java.lang.invoke.VarHandle".equals(calleeClass)
                || "java.lang.invoke.MethodHandle".equals(calleeClass))) {
            return;
        }
        String reason;
        String kind;
        String calleeJarPath;
        if (!index.classExists(calleeClass)) {
            reason = CalleeMethodCheckHandler.REASON_CALLEE_CLASS_NOT_FOUND;
            kind = "b1";
            calleeJarPath = "";
        } else {
            if (calleeParsed[1].startsWith("<")) {
                if (!"<init>".equals(methodNameOnly(calleeParsed[1])) || index.methodExists(calleeClass, calleeParsed[1], returnType)) {
                    return;
                }
                String noiseReason = index.genCompilerProductReason(calleeClass, calleeParsed[1], returnType);
                if (noiseReason == null) {
                    return;
                }
                reason = noiseReason;
                kind = "b3";
                calleeJarPath = index.getClassJarPath(callerClass);
            } else {
                if (index.methodExists(calleeClass, calleeParsed[1], returnType)) {
                    return;
                }
                String noiseReason = index.genCompilerProductReason(calleeClass, calleeParsed[1], returnType);
                reason = noiseReason != null ? noiseReason : CalleeMethodCheckHandler.REASON_CALLEE_METHOD_NOT_FOUND;
                kind = noiseReason != null ? "b3" : "b2";
                // 与现有检查历史行为一致：b.2/b.3 的“被调用方法所在jar”取调用方 jar
                calleeJarPath = index.getClassJarPath(callerClass);
            }
        }

        // catch 守卫后缀：与完整主库口径一致，仅 b.1/b.2 追加（b.3 为编译器产物噪音，不标注）
        if (!"b3".equals(kind)) {
            String guardAnnotation = index.genCatchGuardAnnotation(callerFull, columns[5], parseInt(columns[0]));
            if (guardAnnotation != null) {
                reason = reason + guardAnnotation;
            }
        }

        List<String> chain = index.trace(callerClass);
        boolean traced = !chain.isEmpty();
        String chainText = traced ? String.join(">", chain) + ">" + calleeClass : "";
        CompatibilityPriorityEnum priority = index.classify(callerClass, calleeClass, traced);
        String entry = index.entryMatchResult(chain);
        String[] reachabilityColumns = "b2".equals(kind) && priority.isNeedReview()
                ? genReachabilityColumns(callerFull) : ReachabilityColumnFormatter.EMPTY_COLUMNS;
        String[] record = new String[]{
                reason,
                callerFull,
                columns[5],
                callerClass,
                columns[4],
                callType,
                index.getClassJarPath(callerClass),
                "",
                calleeFull,
                returnType,
                calleeClass,
                calleeJarPath,
                "",
                chainText,
                priority.getCode(),
                entry,
                traceMethodReachability(callerFull),
                reachabilityColumns[0],
                reachabilityColumns[1],
                reachabilityColumns[2],
                reachabilityColumns[3],
                reachabilityColumns[4]
        };
        write(kind, record, priority.isNeedReview(), traced);
    }

    private void scanFieldUsages(File file) throws Exception {
        try (Stream<String> lines = Files.lines(file.toPath(), StandardCharsets.UTF_8)) {
            lines.forEach(line -> {
                try {
                    handleFieldUsageLine(line);
                } catch (Exception e) {
                    throw new RuntimeException(e);
                }
            });
        }
    }

    private void handleFieldUsageLine(String line) throws Exception {
        String[] columns = line.split("\t", -1);
        if (columns.length < 10) {
            return;
        }
        String callerFull = columns[0];
        String[] callerParsed = parseMethod(callerFull);
        if (callerParsed == null) {
            return;
        }
        String callerClass = callerParsed[0];
        String fieldClass = columns[4];
        String fieldName = columns[5];
        String fieldType = columns[6];
        String reason;
        String kind;
        String fieldJarPath;
        if (!index.classExists(fieldClass)) {
            reason = UsedOtherFieldCheckHandler.REASON_FIELD_IN_CLASS_NOT_FOUND;
            kind = "c1";
            fieldJarPath = "";
        } else {
            if (index.fieldExists(fieldClass, fieldName, fieldType)) {
                return;
            }
            if (isConstantInlineSuspect(fieldName, fieldType, "1".equals(columns[2]))) {
                reason = UsedOtherFieldCheckHandler.REASON_CONSTANT_INLINE_SUSPECT;
                kind = "c3";
            } else {
                reason = "未找到被使用的字段";
                kind = "c2";
            }
            fieldJarPath = index.getJarPath(parseInt(columns[9]));
        }
        List<String> chain = index.trace(callerClass);
        String chainText = chain.isEmpty() ? "" : String.join(">", chain) + ">" + fieldClass;
        String entry = index.entryMatchResult(chain);
        String[] reachabilityColumns = "c2".equals(kind) ? genReachabilityColumns(callerFull)
                : ReachabilityColumnFormatter.EMPTY_COLUMNS;
        String[] record = new String[]{
                reason,
                callerFull,
                columns[1],
                callerClass,
                columns[7],
                index.getClassJarPath(callerClass),
                "",
                fieldClass,
                fieldName,
                fieldType,
                fieldJarPath,
                "",
                chainText,
                entry,
                traceMethodReachability(callerFull),
                reachabilityColumns[0],
                reachabilityColumns[1],
                reachabilityColumns[2],
                reachabilityColumns[3],
                reachabilityColumns[4]
        };
        writeField(kind, record);
    }

    /**
     * 方法级调用点可达性：从直接调用方沿 method_call 向上 BFS，命中应用 jar 调用方即“项目类可达”
     * 无方法级查询索引时输出证据不足，避免把“未构建索引”误判为不可达
     */
    private String traceMethodReachability(String callerFullMethod) {
        if (queryIndex == null) {
            return "证据不足（未构建方法级查询索引）";
        }
        String cached = methodReachabilityCache.get(callerFullMethod);
        if (cached != null) {
            return cached;
        }
        Set<String> visited = new HashSet<>();
        visited.add(callerFullMethod);
        Deque<String> queue = new ArrayDeque<>();
        queue.add(callerFullMethod);
        int depth = 0;
        boolean foundCaller = false;
        while (!queue.isEmpty() && depth++ < ClassUpstreamTracer.DEFAULT_MAX_TRACE_DEPTH) {
            int size = queue.size();
            for (int i = 0; i < size; i++) {
                String current = queue.poll();
                List<String> callerList = queryIndex.queryCallerFullMethodsByCalleeFullMethod(current);
                if (callerList.isEmpty()) {
                    continue;
                }
                foundCaller = true;
                for (String caller : callerList) {
                    String[] callerParsed = parseMethod(caller);
                    if (callerParsed == null) {
                        continue;
                    }
                    String jarPath = index.getClassJarPath(callerParsed[0]);
                    if (jarPath != null && !jarPath.isEmpty()
                            && !jarPath.replace('\\', '/').contains("/lib/")) {
                        methodReachabilityCache.put(callerFullMethod, "项目类可达");
                        return "项目类可达";
                    }
                    if (visited.add(caller)) {
                        queue.add(caller);
                    }
                }
            }
        }
        String verdict = foundCaller
                ? "不可达（未追溯到项目类）"
                : "不可达/证据不足（全图零调用方或方法边缺失）";
        methodReachabilityCache.put(callerFullMethod, verdict);
        return verdict;
    }

    /**
     * 生成结构化可达性列：终点类型/终点方法/终点依据/路径深度/路径
     * 与 query_call_chain 同口径（FocusedReachabilityAnalyzer.analyzeMethod）
     */
    private String[] genReachabilityColumns(String callerFullMethod) {
        if (reachabilityAnalyzer == null) {
            return ReachabilityColumnFormatter.EMPTY_COLUMNS;
        }
        UsagePointReachability cached = usagePointReachabilityCache.get(callerFullMethod);
        if (cached == null) {
            try {
                cached = reachabilityAnalyzer.analyzeMethod(callerFullMethod);
            } catch (Exception e) {
                logger.warn("生成调用点可达性路径失败: {}", callerFullMethod, e);
            }
            if (cached == null) {
                return ReachabilityColumnFormatter.EMPTY_COLUMNS;
            }
            usagePointReachabilityCache.put(callerFullMethod, cached);
        }
        return ReachabilityColumnFormatter.format(cached);
    }

    private void write(String kind, String[] record, boolean needReview, boolean traced) throws Exception {
        if ("b1".equals(kind)) {
            b1All.writeDataInLine(record);
            if (needReview) {
                (traced ? b1Review : b1Empty).writeDataInLine(record);
            }
        } else if ("b2".equals(kind)) {
            b2All.writeDataInLine(record);
            if (needReview) {
                (traced ? b2Review : b2Empty).writeDataInLine(record);
            }
        } else {
            b3All.writeDataInLine(record);
            if (needReview) {
                (traced ? b3Review : b3Empty).writeDataInLine(record);
            }
        }
    }

    private void writeField(String kind, String[] record) throws Exception {
        // 字段级记录先缓存，扫描结束后按“字段所在类简单类名”稳定排序再输出
        // 与主库检查一致：按 field_in_simple_class_name 升序分页，同一类内按记录插入顺序
        if ("c1".equals(kind)) {
            c1Records.add(record);
        } else if ("c3".equals(kind)) {
            c3Records.add(record);
        } else {
            c2Records.add(record);
        }
    }

    /**
     * 按字段所在类简单类名稳定排序并输出（c.1/c.2/c.3），与现有检查的 pagination 顺序一致
     */
    private void flushFieldRecords() throws Exception {
        flushFieldRecords(c1Records, c1);
        flushFieldRecords(c2Records, c2);
        flushFieldRecords(c3Records, c3);
    }

    /**
     * 生成二进制契约不兼容提示（仅项目类；无发现时不生成文件）
     */
    private void writeBinaryContractReport() throws Exception {
        List<CompatNoDbBinaryContractChecker.Finding> findingList =
                new CompatNoDbBinaryContractChecker(index).check();
        if (findingList.isEmpty()) {
            logger.info("二进制契约检查未发现项目类不兼容");
            return;
        }
        List<String> lines = new ArrayList<>();
        lines.add("# 二进制契约不兼容");
        lines.add("");
        lines.add("> 仅列项目类与当前包内类型的结构性不兼容；反射、动态代理、运行时注册不在静态判定范围。");
        lines.add("");
        lines.add("| 项目类 | 相关类型 | 问题 | 证据 |");
        lines.add("|---|---|---|---|");
        for (CompatNoDbBinaryContractChecker.Finding finding : findingList) {
            lines.add("| " + finding.getProjectClass() + " | " + finding.getRelatedClass() + " | "
                    + finding.getIssue() + " | " + finding.getEvidence().replace('|', '/') + " |");
        }
        Files.write(new File(outputDir, FILE_NAME_BINARY_CONTRACT).toPath(), lines, StandardCharsets.UTF_8);
        logger.info("二进制契约检查完成，发现 {} 条项目类不兼容", findingList.size());
    }

    private void flushFieldRecords(List<String[]> records, WriterSupportHeader writer) throws Exception {
        if (records.isEmpty()) {
            return;
        }
        // 主库（H2 MySQL 模式）按 simple_class_name 排序为大小写不敏感，这里保持一致
        records.sort(Comparator.comparing((String[] record) -> fieldInSimpleClassName(record),
                String.CASE_INSENSITIVE_ORDER));
        for (String[] record : records) {
            writer.writeDataInLine(record);
        }
        records.clear();
    }

    // 字段所在类（第8列）的唯一类名：唯一简单名用简单名，同名类用完整类名（与主库 field_in_simple_class_name 一致）
    private String fieldInSimpleClassName(String[] record) {
        if (record.length <= 7 || record[7] == null) {
            return "";
        }
        String className = record[7];
        String unique = index.queryUniqueClassName(className);
        if (unique != null) {
            return unique;
        }
        // 主库 querySimpleClassName 对不在类表中的类同样返回简单类名
        int dot = className.lastIndexOf('.');
        return dot >= 0 ? className.substring(dot + 1) : className;
    }

    private void closeWriters() {
        IOUtils.closeQuietly(b1All);
        IOUtils.closeQuietly(b1Review);
        IOUtils.closeQuietly(b1Empty);
        IOUtils.closeQuietly(b2All);
        IOUtils.closeQuietly(b2Review);
        IOUtils.closeQuietly(b2Empty);
        IOUtils.closeQuietly(b3All);
        IOUtils.closeQuietly(b3Review);
        IOUtils.closeQuietly(b3Empty);
        IOUtils.closeQuietly(c1);
        IOUtils.closeQuietly(c2);
        IOUtils.closeQuietly(c3);
    }

    private boolean isParseIgnoreMethod(String methodWithArgs) {
        return "hashCode()".equals(methodWithArgs) || "equals(java.lang.Object)".equals(methodWithArgs);
    }

    private boolean isConstantInlineSuspect(String fieldName, String fieldType, boolean staticAccess) {
        if (!staticAccess || fieldName == null || fieldName.isEmpty() || fieldType == null) {
            return false;
        }
        for (char c : fieldName.toCharArray()) {
            if (Character.isLowerCase(c)) {
                return false;
            }
        }
        return isPrimitive(fieldType) || fieldType.startsWith("java.lang.String");
    }

    private boolean isPrimitive(String type) {
        return "byte".equals(type) || "short".equals(type) || "int".equals(type) || "long".equals(type)
                || "float".equals(type) || "double".equals(type) || "boolean".equals(type) || "char".equals(type)
                || "void".equals(type);
    }

    private String[] parseMethod(String fullMethod) {
        if (fullMethod == null) {
            return null;
        }
        int paren = fullMethod.indexOf('(');
        String base = paren >= 0 ? fullMethod.substring(0, paren) : fullMethod;
        int colon = base.lastIndexOf(':');
        if (colon <= 0) {
            return null;
        }
        String methodName = paren >= 0 ? base.substring(colon + 1) + fullMethod.substring(paren) : base.substring(colon + 1);
        return new String[]{base.substring(0, colon), methodName};
    }

    private String methodNameOnly(String methodWithArgs) {
        int paren = methodWithArgs.indexOf('(');
        return paren >= 0 ? methodWithArgs.substring(0, paren) : methodWithArgs;
    }

    private int parseInt(String value) {
        try {
            return Integer.parseInt(value);
        } catch (Exception ignored) {
            return 0;
        }
    }
}