package com.adrninistrator.jacg.runner;

import com.adrninistrator.jacg.common.DC;
import com.adrninistrator.jacg.common.JACGConstants;
import com.adrninistrator.jacg.common.enums.DbTableInfoEnum;
import com.adrninistrator.jacg.common.enums.OutputDetailEnum;
import com.adrninistrator.jacg.common.enums.SqlKeyEnum;
import com.adrninistrator.jacg.conf.ConfigureWrapper;
import com.adrninistrator.jacg.conf.enums.ConfigKeyEnum;
import com.adrninistrator.jacg.conf.enums.OtherConfigFileUseSetEnum;
import com.adrninistrator.jacg.dto.callgraph.CallGraphNode4Callee;
import com.adrninistrator.jacg.dto.callgraph.CallGraphQueryStats;
import com.adrninistrator.jacg.dto.callgraph.CallerBatchCache;
import com.adrninistrator.jacg.dto.callgraph.SuperCallChildInfo;
import com.adrninistrator.jacg.dto.method.MethodAndHash;
import com.adrninistrator.jacg.dto.methodcall.MethodCallLineData;
import com.adrninistrator.jacg.dto.methodcall.MethodCallLineData4Ee;
import com.adrninistrator.jacg.dto.task.CalleeTaskInfo;
import com.adrninistrator.jacg.dto.task.FindMethodTaskElement;
import com.adrninistrator.jacg.dto.task.FindMethodTaskInfo;
import com.adrninistrator.jacg.dto.writedb.WriteDbData4MethodCall;
import com.adrninistrator.jacg.dto.writedb.WriteDbData4MethodInfo;
import com.adrninistrator.jacg.runner.base.AbstractRunnerGenAllCallGraph;
import com.adrninistrator.jacg.util.JACGCallGraphFileUtil;
import com.adrninistrator.jacg.util.JACGClassMethodUtil;
import com.adrninistrator.jacg.util.JACGFileUtil;
import com.adrninistrator.jacg.util.JACGSqlUtil;
import com.adrninistrator.javacg2.common.JavaCG2CommonNameConstants;
import com.adrninistrator.javacg2.common.JavaCG2Constants;
import com.adrninistrator.javacg2.common.enums.JavaCG2CallTypeEnum;
import com.adrninistrator.javacg2.common.enums.JavaCG2YesNoEnum;
import com.adrninistrator.javacg2.dto.counter.JavaCG2Counter;
import com.adrninistrator.javacg2.dto.stack.ListAsStack;
import com.adrninistrator.javacg2.exceptions.JavaCG2RuntimeException;
import com.adrninistrator.javacg2.markdown.writer.MarkdownWriter;
import com.adrninistrator.javacg2.util.JavaCG2ClassMethodUtil;
import com.adrninistrator.javacg2.util.JavaCG2FileUtil;
import com.adrninistrator.javacg2.util.JavaCG2Util;
import org.apache.commons.io.IOUtils;
import org.apache.commons.lang3.StringUtils;
import org.apache.commons.lang3.tuple.ImmutablePair;
import org.apache.commons.lang3.tuple.Pair;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.BufferedWriter;
import java.io.File;
import java.io.IOException;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * @author adrninistrator
 * @date 2021/6/20
 * @description: 生成调用指定类方法向上的完整调用链
 */

public class RunnerGenAllGraph4Callee extends AbstractRunnerGenAllCallGraph {
    private static final Logger logger = LoggerFactory.getLogger(RunnerGenAllGraph4Callee.class);

    // 生成调用链过程的查询打点统计（提速决策数据依据，配置开关 call.graph.gen.stats）
    private CallGraphQueryStats queryStats;

    // 调用方边批量查询大小（一次查100条替代逐条查询，消除~50%的空结果查询）
    private static final int CALLER_QUERY_BATCH_SIZE = 100;

    // 有上层调用边的被调用方法HASH集合（生成开始时一次性加载，用于预判无调用方的方法不发空结果DB查询）
    private Set<String> calleeMethodHashWithEdgeSet;

    /*
        当前生成的方法完整调用链数据Map
        key {被调用方完整方法}:{被调用方方法返回类型}
        value   向上的方法完整调用链数据
     */
    private Map<String, List<MethodCallLineData4Ee>> allMethodCallLineData4EeMap;

    public RunnerGenAllGraph4Callee() {
        super();
    }

    public RunnerGenAllGraph4Callee(ConfigureWrapper configureWrapper) {
        super(configureWrapper);
    }

    @Override
    public boolean preHandle() {
        // 公共预处理
        if (!commonPreHandle()) {
            return false;
        }

        // 读取配置文件中指定的需要处理的任务
        if (!readTaskInfo(OtherConfigFileUseSetEnum.OCFUSE_METHOD_CLASS_4CALLEE)) {
            return false;
        }

        // 创建输出文件所在目录
        if (!createOutputDir(JACGConstants.DIR_OUTPUT_GRAPH_FOR_CALLEE)) {
            return false;
        }
        // 创建表达式管理类，需要在currentOutputDirPath赋值后执行
        createElManager();
        return true;
    }

    @Override
    public void handle() {
        // 执行实际处理
        if (!operate()) {
            // 记录执行失败的任务信息
            recordTaskFail();
            return;
        }

        if (someTaskFail) {
            return;
        }

        // 打印提示信息
        printNoticeInfo();
    }

    // 执行实际处理
    private boolean operate() {
        // 初始化查询打点统计
        queryStats = new CallGraphQueryStats(configureWrapper.getMainConfig(ConfigKeyEnum.CKE_CALL_GRAPH_GEN_STATS));
        long totalStartTime = System.currentTimeMillis();

        // 生成需要处理的任务信息
        Map<String, CalleeTaskInfo> calleeTaskInfoMap = genCalleeTaskInfo();
        if (calleeTaskInfoMap == null) {
            logger.error("执行失败，请检查配置文件内容 {}", OtherConfigFileUseSetEnum.OCFUSE_METHOD_CLASS_4CALLEE.genConfigUsage());
            return false;
        }
        if (calleeTaskInfoMap.isEmpty()) {
            logger.warn("查询需要执行的任务为空，请检查配置文件内容 {}", OtherConfigFileUseSetEnum.OCFUSE_METHOD_CLASS_4CALLEE.genConfigUsage());
            return true;
        }

        if (callGraphReturnInMemory) {
            // 需要在内存中返回调用链数据
            allMethodCallLineData4EeMap = new HashMap<>();
        }

        // 一次性加载有上层调用边的被调用方法HASH集合（用于预判无调用方的方法，避免对其发起注定为空的DB查询）
        if (!loadCalleeMethodHashWithEdgeSet()) {
            return false;
        }

        // 创建线程池，不指定任务数量，因为在对类进行处理时实际需要处理的方法数无法提前知道
        createThreadPoolExecutor(null);

        // 遍历需要处理的任务
        for (Map.Entry<String, CalleeTaskInfo> calleeTaskInfoEntry : calleeTaskInfoMap.entrySet()) {
            // 处理一个被调用类
            if (!handleOneCalleeClass(calleeTaskInfoEntry)) {
                // 等待直到任务执行完毕
                wait4TPEDone();
                // 失败路径同样输出查询打点统计摘要（已处理任务的统计数据仍有决策价值）
                logger.info(queryStats.genSummary(System.currentTimeMillis() - totalStartTime));
                return false;
            }
        }

        // 等待直到任务执行完毕
        wait4TPEDone();
        // 输出查询打点统计摘要（生成结束后）
        logger.info(queryStats.genSummary(System.currentTimeMillis() - totalStartTime));
        return true;
    }

    // 生成需要处理的任务信息
    private Map<String, CalleeTaskInfo> genCalleeTaskInfo() {
        /*
            当前方法返回的Map，每个键值对代表一个类
            含义
            key: 类名（简单类名或完整类名）
            value: 任务信息
         */
        Map<String, CalleeTaskInfo> calleeTaskInfoMap = new HashMap<>();
        // 生成需要处理的类名Set
        for (String task : taskSet) {
            String[] taskArray = StringUtils.splitPreserveAllTokens(task, JavaCG2Constants.FLAG_COLON);
            if (taskArray.length != 1 && taskArray.length != 2) {
                logger.error("配置文件指定的任务信息非法 {} {}", task, OtherConfigFileUseSetEnum.OCFUSE_METHOD_CLASS_4CALLEE.genConfigUsage());
                return null;
            }

            String className = taskArray[0];
            if (!JACGClassMethodUtil.checkValidClassName(className)) {
                logger.error("不是合法的类名 {}", task);
                return null;
            }
            // 获取唯一类名（简单类名或完整类名）
            String simpleClassName = dbOperWrapper.querySimpleClassNameInTask(className);
            if (StringUtils.isBlank(simpleClassName)) {
                logger.error("未查询到唯一类名 {}", task);
                // 使用任务中指定的类名，避免后续生成!not_found文件时文件名中出现null
                simpleClassName = className;
            }
            CalleeTaskInfo calleeTaskInfo = calleeTaskInfoMap.computeIfAbsent(simpleClassName, k -> new CalleeTaskInfo());
            if (taskArray.length == 1) {
                // 仅指定了类名，需要处理所有的方法
                if (calleeTaskInfo.getMethodInfoMap() != null) {
                    logger.warn("{} 类指定了处理指定方法，也指定了处理全部方法，对该类的全部方法都会进行处理", simpleClassName);
                }

                calleeTaskInfo.setGenAllMethods(true);
            } else {
                // 除类名外还指定了方法信息，只处理指定的方法
                if (calleeTaskInfo.isGenAllMethods()) {
                    logger.warn("{} 类指定了处理全部方法，也指定了处理指定方法，对该类的全部方法都会进行处理", simpleClassName);
                    continue;
                }

                Map<String, String> methodInfoMap = calleeTaskInfo.getMethodInfoMap();
                if (methodInfoMap == null) {
                    methodInfoMap = new HashMap<>();
                    calleeTaskInfo.setMethodInfoMap(methodInfoMap);
                }
                String methodInfo = taskArray[1];
                 /*
                    以下put的数据：
                    key: 配置文件中指定的任务原始文本
                    value: 配置文件中指定的方法名或代码行号
                  */
                methodInfoMap.put(task, methodInfo);

                if (!JavaCG2Util.isNumStr(methodInfo)) {
                    // 当有指定通过方法名而不是代码行号获取方法时，设置对应标志 
                    calleeTaskInfo.setFindMethodByName(true);
                }
            }
        }
        return calleeTaskInfoMap;
    }

    // 处理一个被调用类
    private boolean handleOneCalleeClass(Map.Entry<String, CalleeTaskInfo> calleeTaskInfoEntry) {
        String startCalleeSimpleClassName = calleeTaskInfoEntry.getKey();
        CalleeTaskInfo calleeTaskInfo = calleeTaskInfoEntry.getValue();

        // 查询被调用类的全部方法信息
        List<FindMethodTaskElement> findMethodTaskElementList = Collections.emptyList();

        if (calleeTaskInfo.isGenAllMethods() || calleeTaskInfo.isFindMethodByName()) {
            // 假如需要生成指定类的全部方法向上调用链，或需要根据方法名查询方法时，需要查询被调用类的全部方法信息
            findMethodTaskElementList = queryMethodsOfCalleeClass(startCalleeSimpleClassName);
        }

        if (calleeTaskInfo.isGenAllMethods()) {
            // 需要生成指定类的全部方法向上调用链
            if (findMethodTaskElementList.isEmpty()) {
                logger.warn("以下类需要为所有方法生成向上方法完整调用链，但未查找到其他方法调用该类的方法\n{}", startCalleeSimpleClassName);
                return genNotFoundFile(startCalleeSimpleClassName, "");
            }

            for (FindMethodTaskElement findMethodTaskElement : findMethodTaskElementList) {
                // 处理一个被调用方法
                if (!handleOneCalleeMethod(startCalleeSimpleClassName, findMethodTaskElement, null)) {
                    return false;
                }
            }
            return true;
        }

        // 生成指定类的名称或代码行号匹配的方法向上调用链
        for (Map.Entry<String, String> methodInfoEntry : calleeTaskInfo.getMethodInfoMap().entrySet()) {
            String origTaskText = methodInfoEntry.getKey();
            String methodInfoInTask = methodInfoEntry.getValue();
            if (!JavaCG2Util.isNumStr(methodInfoInTask)) {
                // 通过方法名查找对应的方法并处理
                if (!handleOneCalleeMethodByName(startCalleeSimpleClassName, findMethodTaskElementList, origTaskText, methodInfoInTask)) {
                    return false;
                }
            } else {
                // 通过代码行号查找对应的方法并处理
                if (!handleOneCalleeMethodByLineNumber(startCalleeSimpleClassName, origTaskText, methodInfoInTask)) {
                    return false;
                }
            }
        }
        return true;
    }

    // 查询被调用类的全部方法信息
    private List<FindMethodTaskElement> queryMethodsOfCalleeClass(String calleeSimpleClassName) {
        List<FindMethodTaskElement> findMethodTaskElementList = new ArrayList<>();

        // 查找指定被调用类的全部方法
        SqlKeyEnum sqlKeyEnum = SqlKeyEnum.MC_QUERY_CALLEE_ALL_METHODS;
        String sql = dbOperWrapper.getCachedSql(sqlKeyEnum);
        if (sql == null) {
            sql = "select distinct " + JACGSqlUtil.joinColumns(DC.MC_CALLEE_METHOD_HASH, DC.MC_CALLEE_FULL_METHOD, DC.MC_RAW_RETURN_TYPE) +
                    " from " + DbTableInfoEnum.DTIE_METHOD_CALL.getTableName() +
                    " where " + DC.MC_CALLEE_SIMPLE_CLASS_NAME + " = ?";
            sql = dbOperWrapper.cacheSql(sqlKeyEnum, sql);
        }

        Set<String> handledCalleeMethodHashSet = new HashSet<>();
        List<WriteDbData4MethodCall> calleeMethodList = dbOperator.queryList(sql, WriteDbData4MethodCall.class, calleeSimpleClassName);
        if (!JavaCG2Util.isCollectionEmpty(calleeMethodList)) {
            // 在方法调用表中找到当前方法被调用的记录
            for (WriteDbData4MethodCall methodCall : calleeMethodList) {
                handledCalleeMethodHashSet.add(methodCall.getCalleeMethodHash());
                FindMethodTaskElement findMethodTaskElement = new FindMethodTaskElement(methodCall.getCalleeMethodHash(), methodCall.getCalleeFullMethod(),
                        methodCall.getRawReturnType());
                findMethodTaskElementList.add(findMethodTaskElement);
            }
        }

        // 从方法信息表查询指定类的方法，可能存在未被其他方法调用的方法，补充到任务中
        List<WriteDbData4MethodInfo> methodInfoList = methodInfoHandler.queryMethodInfoByClass(calleeSimpleClassName);
        if (!JavaCG2Util.isCollectionEmpty(methodInfoList)) {
            for (WriteDbData4MethodInfo methodInfo : methodInfoList) {
                if (!handledCalleeMethodHashSet.add(methodInfo.getMethodHash())) {
                    continue;
                }
                FindMethodTaskElement findMethodTaskElement = new FindMethodTaskElement(methodInfo.getMethodHash(), methodInfo.getFullMethod(), methodInfo.getReturnType());
                findMethodTaskElementList.add(findMethodTaskElement);
            }
        }

        return findMethodTaskElementList;
    }

    // 处理一个被调用方法
    private boolean handleOneCalleeMethod(String startCalleeSimpleClassName,
                                          FindMethodTaskElement findMethodTaskElement,
                                          String origTaskText) {
        // 等待直到允许任务执行
        wait4TPEAllowExecute();

        executeByTPE(() -> {
            long taskStartTime = System.nanoTime();
            try {
                // 执行处理一个被调用方法
                if (!doHandleOneCalleeMethod(startCalleeSimpleClassName, findMethodTaskElement, origTaskText)) {
                    // 记录执行失败的任务信息
                    recordTaskFail(origTaskText != null ? origTaskText : findMethodTaskElement.getFullMethod());
                }
            } catch (Throwable e) {
                logger.error("error {} ", origTaskText, e);
                // 记录执行失败的任务信息
                recordTaskFail(origTaskText != null ? origTaskText : findMethodTaskElement.getFullMethod());
            } finally {
                queryStats.recordTask(System.nanoTime() - taskStartTime);
            }
        });
        return true;
    }

    // 执行处理一个被调用方法
    private boolean doHandleOneCalleeMethod(String startCalleeSimpleClassName,
                                            FindMethodTaskElement findMethodTaskElement,
                                            String origTaskText) {
        String startCalleeMethodHash = findMethodTaskElement.getMethodHash();
        String startCalleeFullMethod = findMethodTaskElement.getFullMethod();

        BufferedWriter callGraphWriter = null;
        JavaCG2Counter callGraphNumCounter = new JavaCG2Counter();
        String outputFilePath4Method = null;
        try {
            if (callGraphWriteToFile) {
                // 调用链数据需要生成文件
                String startMethodName = JavaCG2ClassMethodUtil.getMethodNameFromFull(startCalleeFullMethod);
                // 生成方法对应的调用链文件名
                String outputFileName = chooseCallGraphFileName(startCalleeSimpleClassName, startMethodName, startCalleeMethodHash);
                // 处理文件名超长（仅超长时截断并追加短HASH，避免完整路径超过Windows MAX_PATH导致文件创建失败）
                outputFileName = JACGCallGraphFileUtil.limitCallGraphFileNameLength(outputFileName, currentOutputDirPath);
                outputFilePath4Method = currentOutputDirPath + File.separator + outputFileName + JavaCG2Constants.EXT_TXT;
                logger.debug("当前方法输出的调用链文件名 {}", outputFilePath4Method);

                // 记录生成调用链的方法与文件完整路径
                recordCallGraphFilePath(startCalleeFullMethod, origTaskText, outputFilePath4Method);

                // 判断文件是否生成过
                if (!writtenFileNameSet.add(outputFilePath4Method)) {
                    logger.info("当前文件已生成过，不再处理 {} {} {}", origTaskText, startCalleeFullMethod, outputFilePath4Method);
                    return true;
                }

                long fileOperStartTime = System.nanoTime();
                callGraphWriter = JavaCG2FileUtil.genBufferedWriter(outputFilePath4Method);
                queryStats.recordFileOper(System.nanoTime() - fileOperStartTime);
            }
            // 判断配置文件中是否已指定忽略当前方法
            if (ignoreCurrentMethodCall(null, null, startCalleeFullMethod, 0)) {
                logger.info("配置文件中已指定忽略当前方法，不处理 {}", startCalleeFullMethod);
                return true;
            }

            // 记录一个被调用方法的调用链信息
            return recordOneCalleeMethod(startCalleeMethodHash, startCalleeFullMethod, findMethodTaskElement.getReturnType(), callGraphWriter, callGraphNumCounter);
        } catch (Exception e) {
            logger.error("error {} ", startCalleeFullMethod, e);
            return false;
        } finally {
            if (callGraphWriter != null) {
                long fileOperStartTime = System.nanoTime();
                IOUtils.closeQuietly(callGraphWriter);
                if (callGraphNumCounter.getCount() == 0) {
                    // 方法对应的调用链为空，修改调用链文件名为空文件
                    renameCallGraphFile2Empty(outputFilePath4Method);
                }
                queryStats.recordFileOper(System.nanoTime() - fileOperStartTime);
            }
        }
    }

    // 记录一个被调用方法的调用链信息
    private boolean recordOneCalleeMethod(String startCalleeMethodHash, String startCalleeFullMethod, String startCalleeMethodReturnType, BufferedWriter callGraphWriter,
                                          JavaCG2Counter callGraphNumCounter) throws IOException {
        // 生成起始方法的当前行调用链数据
        MethodCallLineData4Ee startMethodCallLineData4Ee = new MethodCallLineData4Ee(JACGConstants.CALL_GRAPH_METHOD_LEVEL_START, null, 0, startCalleeFullMethod,
                startCalleeMethodHash, startCalleeMethodHash, startCalleeMethodReturnType, 0, null, null);

        StringBuilder methodCallLineStr = new StringBuilder();

        // 在文件第1行写入当前方法的完整信息
        methodCallLineStr.append(startCalleeFullMethod).append(JavaCG2Constants.NEW_LINE);

        // 生成起始被调用方法信息（包含方法注解信息、方法调用业务功能数据）
        long rowGenStartTime = System.nanoTime();
        String startCalleeInfo = genCallerInfo(startMethodCallLineData4Ee);
        queryStats.recordRowGen(System.nanoTime() - rowGenStartTime);
        if (startCalleeInfo == null) {
            return false;
        }

        // 生成方法完整调用链每行数据字符串
        if (callGraphWriter != null) {
            // 起始方法不在此时写入文件，在后续加入List处理时再写入文件，使起使方法未被其他方法调用时也能加上入口方法标志
            callGraphWriter.write(methodCallLineStr.toString());
        }
        if (callGraphReturnInMemory) {
            // 方法完整调用链当前行的数据记录到用于返回的列表
            String startCalleeMethod = JavaCG2ClassMethodUtil.genFullMethodWithReturnType(startCalleeFullMethod, startCalleeMethodReturnType);
            List<MethodCallLineData4Ee> methodCallLineData4EeList = allMethodCallLineData4EeMap.computeIfAbsent(startCalleeMethod, k -> new ArrayList<>());
            methodCallLineData4EeList.add(startMethodCallLineData4Ee);
        }

        // 根据指定的调用方方法HASH，查找所有被调用的方法信息
        return genAllGraph4Callee(startCalleeMethodHash, startCalleeFullMethod, startCalleeMethodReturnType, startMethodCallLineData4Ee, callGraphWriter, callGraphNumCounter);
    }

    // 通过方法名查找对应的方法并处理
    private boolean handleOneCalleeMethodByName(String calleeSimpleClassName, List<FindMethodTaskElement> findMethodTaskElementList, String origTaskText,
                                                String methodInfoInTask) {
        List<FindMethodTaskElement> usedFindMethodTaskElementList = new ArrayList<>();

        // 遍历从数据库中查找到的方法信息，查找当前指定的方法名或参数匹配的方法
        for (FindMethodTaskElement findMethodTaskElement : findMethodTaskElementList) {
            String methodNameAndArgs = JACGClassMethodUtil.getMethodNameWithArgsFromFull(findMethodTaskElement.getFullMethod());
            if (StringUtils.startsWith(methodNameAndArgs, methodInfoInTask)) {
                usedFindMethodTaskElementList.add(findMethodTaskElement);
            }
        }

        if (usedFindMethodTaskElementList.isEmpty()) {
            // 未查找到匹配的方法，生成空文件
            logger.warn("未找到指定的被调用方法 {} {}", calleeSimpleClassName, methodInfoInTask);
            return genNotFoundFile(calleeSimpleClassName, methodInfoInTask);
        }

        for (FindMethodTaskElement findMethodTaskElement : usedFindMethodTaskElementList) {
            // 处理一个被调用方法
            if (!handleOneCalleeMethod(calleeSimpleClassName, findMethodTaskElement, origTaskText)) {
                return false;
            }
        }
        return true;
    }

    // 通过代码行号查找对应的方法并处理
    private boolean handleOneCalleeMethodByLineNumber(String calleeSimpleClassName, String origTaskText, String methodInfoInTask) {
        int methodLineNum = Integer.parseInt(methodInfoInTask);

        // 通过代码行号获取对应方法
        FindMethodTaskInfo findMethodTaskInfo = findMethodByLineNumber(true, calleeSimpleClassName, methodLineNum);
        if (findMethodTaskInfo.isGenNotFoundFile()) {
            // 需要生成空文件
            return genNotFoundFile(calleeSimpleClassName, methodInfoInTask);
        }

        List<FindMethodTaskElement> taskElementList = findMethodTaskInfo.getTaskElementList();
        for (FindMethodTaskElement findMethodTaskElement : taskElementList) {
            // 处理一个被调用方法
            if (!handleOneCalleeMethod(calleeSimpleClassName, findMethodTaskElement, origTaskText)) {
                return false;
            }
        }
        return true;
    }

    // 生成代表任务中指定的类或方法不存在的文件
    private boolean genNotFoundFile(String calleeSimpleClassName, String methodInfoInTask) {
        if (!callGraphWriteToFile) {
            // 不生成文件
            return true;
        }
        String notFoundFileName = methodInfoInTask == null ? JACGCallGraphFileUtil.genNotFoundGraphFileName(calleeSimpleClassName) :
                JACGCallGraphFileUtil.genNotFoundGraphFileName(calleeSimpleClassName, methodInfoInTask);
        // 处理文件名超长（仅超长时截断并追加短HASH，避免完整路径超过Windows MAX_PATH导致文件创建失败）
        notFoundFileName = JACGCallGraphFileUtil.limitCallGraphFileNameLength(notFoundFileName, currentOutputDirPath);
        String outputFilePath = currentOutputDirPath + File.separator + notFoundFileName;
        logger.info("生成代表任务中指定的类或方法不存在的文件 {} {} {}", calleeSimpleClassName, methodInfoInTask, outputFilePath);
        // 创建文件
        return JACGFileUtil.createNewFile(outputFilePath);
    }

    /**
     * 根据指定的被调用方方法HASH，查找所有调用方法信息
     *
     * @param startCalleeMethodHash
     * @param startCalleeFullMethod
     * @param startCalleeMethodReturnType
     * @param startMethodCallLineData4Ee
     * @param callGraphWriter
     * @param callGraphNumCounter
     * @return
     * @throws IOException
     */
    private boolean genAllGraph4Callee(String startCalleeMethodHash, String startCalleeFullMethod, String startCalleeMethodReturnType,
                                       MethodCallLineData4Ee startMethodCallLineData4Ee, BufferedWriter callGraphWriter, JavaCG2Counter callGraphNumCounter) throws IOException {
        // 记录当前处理的方法调用信息的栈
        ListAsStack<CallGraphNode4Callee> callGraphNode4CalleeStack = new ListAsStack<>();
        // 记录父类方法调用子类方法对应信息的栈
        ListAsStack<SuperCallChildInfo> superCallChildInfoStack = new ListAsStack<>();
        // 记录需要写入文件的方法完整调用链内容
        List<MethodCallLineData4Ee> methodCallLineData4EeList = new ArrayList<>();
        methodCallLineData4EeList.add(startMethodCallLineData4Ee);

        // 初始加入最下层节点，callerMethodHash设为null
        CallGraphNode4Callee callGraphNode4CalleeHead = new CallGraphNode4Callee(startCalleeMethodHash, null, startCalleeFullMethod, startCalleeMethodReturnType);
        callGraphNode4CalleeStack.push(callGraphNode4CalleeHead);

        while (true) {
            // 从栈顶获取当前正在处理的节点
            CallGraphNode4Callee callGraphNode4Callee = callGraphNode4CalleeStack.peek();

            // 查询当前节点的一个上层调用方法
            WriteDbData4MethodCall methodCall = queryOneCallerMethod(callGraphNode4Callee);
            if (methodCall == null) {
                // 查询到调用方法为空时的处理
                if (handleCallerEmptyResult(callGraphNode4CalleeStack, superCallChildInfoStack, methodCallLineData4EeList, callGraphWriter)) {
                    return true;
                }
                continue;
            }

            String calleeFullMethod = callGraphNode4Callee.getCalleeFullMethod();
            String rawCallerFullMethod = methodCall.getCallerFullMethod();
            String rawCallerMethodHash = methodCall.getCallerMethodHash();
            int methodCallId = methodCall.getCallId();
            int enabled = methodCall.getEnabled();
            String callType = methodCall.getCallType();

            // 处理父类方法调用子类方法的相关信息
            MethodAndHash callerMethodAndHash = handleSuperCallChildInfo(superCallChildInfoStack, callGraphNode4CalleeStack.getHead(), calleeFullMethod, rawCallerFullMethod,
                    methodCall.getCallerReturnType(), callType, rawCallerMethodHash);
            if (callerMethodAndHash == null) {
                // 处理失败
                return false;
            }

            String actualCallerFullMethod = callerMethodAndHash.getFullMethod();
            String actualCallerMethodHash = callerMethodAndHash.getMethodHash();
            int callFlags = methodCall.getCallFlags();

            // 处理被忽略的方法
            if (handleIgnoredMethod(callType, actualCallerFullMethod, calleeFullMethod, actualCallerMethodHash, rawCallerMethodHash, callGraphNode4CalleeStack, enabled,
                    methodCallId, callFlags)) {
                continue;
            }

            // 获取方法调用层级
            int methodCallLevel = callGraphNode4CalleeStack.getHead() + 1;
            if (genCallGraphDepthLimit > 0 && methodCallLevel > genCallGraphDepthLimit) {
                if (logger.isDebugEnabled()) {
                    logger.debug("方法调用深度超过限制 {} {}", startCalleeFullMethod, methodCallLevel);
                }
                // 更新当前处理节点的调用方方法HASH
                callGraphNode4CalleeStack.peek().setCallerMethodHash(rawCallerMethodHash);
                continue;
            }

            // 生成方法完整调用链当前行的数据
            MethodCallLineData4Ee methodCallLineData4Ee = new MethodCallLineData4Ee(methodCallLevel, methodCall.getCallerSimpleClassName(), methodCall.getCallerLineNumber(),
                    actualCallerFullMethod, rawCallerMethodHash, actualCallerMethodHash, methodCall.getCallerReturnType(), methodCallId, callFlags, callType);

            // 检查是否出现循环调用
            Integer cycleCallLevel = checkCycleCall(callGraphNode4CalleeStack, actualCallerMethodHash, actualCallerFullMethod);
            methodCallLineData4Ee.setCycleCallLevel(cycleCallLevel);

            // 生成调用方法信息（包含方法注解信息等）
            // 无论方法完整调用链是否写文件，都需要添加
            methodCallLineData4EeList.add(methodCallLineData4Ee);
            if (callGraphReturnInMemory) {
                // 方法完整调用链当前行的数据记录到用于返回的列表
                String startCalleeMethod = JavaCG2ClassMethodUtil.genFullMethodWithReturnType(startCalleeFullMethod, startCalleeMethodReturnType);
                List<MethodCallLineData4Ee> tmpMethodCallLineData4EeList = allMethodCallLineData4EeMap.computeIfAbsent(startCalleeMethod, k -> new ArrayList<>());
                tmpMethodCallLineData4EeList.add(methodCallLineData4Ee);
            }
            // 增加当前被调用方法的直接或间接的调用方法的数量，从栈顶到栈底
            for (int i = 0; i < callGraphNode4CalleeStack.getHead(); i++) {
                callGraphNode4CalleeStack.getElementAt(i).addCallTimes();
            }

            // 查询到记录
            int callGraphNum = callGraphNumCounter.addAndGet(1);
            if (callGraphNum % JACGConstants.NOTICE_LINE_NUM == 0) {
                // 打印当前的记录数量
                printCallTimes(callGraphNum, startCalleeFullMethod, callGraphNode4CalleeStack, false, 100);
            }
            if (genCallGraphNumLimit > 0 && callGraphNum >= genCallGraphNumLimit) {
                // 处理方法调用数量已达到限制的方法
                handleNumExceedMethod(startCalleeFullMethod, callGraphNum, callGraphWriter, methodCallLineData4EeList);
                return true;
            }

            // 记录可能出现一对多的方法调用
            if (!recordMethodCallMayBeMulti(methodCallId, callType)) {
                return false;
            }

            // 更新当前处理节点的callerMethodHash，使用原始调用方法HASH+长度
            callGraphNode4CalleeStack.peek().setCallerMethodHash(rawCallerMethodHash);

            if (cycleCallLevel != null) {
                // 将当前处理的层级指定到循环调用的节点，不再往上处理调用方法
                continue;
            }

            // 继续上一层处理
            CallGraphNode4Callee nextCallGraphNode4Callee = new CallGraphNode4Callee(actualCallerMethodHash, null, actualCallerFullMethod,
                    callerMethodAndHash.getMethodReturnType());
            callGraphNode4CalleeStack.push(nextCallGraphNode4Callee);
        }
    }

    // 打印当前的记录数量
    private void printCallTimes(int callGraphNum, String startCalleeFullMethod, ListAsStack<CallGraphNode4Callee> callGraphNode4CalleeStack, boolean printAll, int percentage) {
        logger.debug("方法调用数量达到 {} {}", callGraphNum, startCalleeFullMethod);
        boolean exit = false;
        // 打印方法调用信息的栈中各个方法对应的调用方法数量
        int maxCallTimes = -1;
        for (int i = 0; i < callGraphNode4CalleeStack.getHead(); i++) {
            CallGraphNode4Callee currCallGraphNode4Callee = callGraphNode4CalleeStack.getElementAt(i);
            if (maxCallTimes < 0) {
                maxCallTimes = currCallGraphNode4Callee.getCallTimes();
            } else if (!printAll && currCallGraphNode4Callee.getCallTimes() * percentage < maxCallTimes) {
                // 假如当前的方法调用数量不到最大数量的1/n则结束
                exit = true;
            }
            logger.debug("方法调用信息的栈的层级 {} 被调用方法 {} 直接或间接的调用方法数量 {}", i, currCallGraphNode4Callee.getCalleeFullMethod(), currCallGraphNode4Callee.getCallTimes());
            if (exit) {
                break;
            }
        }
    }

    /**
     * 查询到调用方法为空时的处理
     *
     * @param callGraphNode4CalleeStack
     * @param superCallChildInfoStack
     * @param methodCallLineData4EeList
     * @return true: 需要结束循环 false: 不结束循环
     */
    private boolean handleCallerEmptyResult(ListAsStack<CallGraphNode4Callee> callGraphNode4CalleeStack, ListAsStack<SuperCallChildInfo> superCallChildInfoStack,
                                            List<MethodCallLineData4Ee> methodCallLineData4EeList, BufferedWriter callGraphWriter) throws IOException {
        if (callGraphNode4CalleeStack.atBottom()) {
            // 当前处理的节点为最下层节点，结束循环
            // 将调用方法列表中最后一条记录设置为入口方法并写入文件
            markMethodAsEntryAndWrite(methodCallLineData4EeList, callGraphWriter);
            return true;
        }

        if (!superCallChildInfoStack.isEmpty()) {
            // 记录父类方法调用子类方法对应信息的栈非空
            SuperCallChildInfo topSuperCallChildInfo = superCallChildInfoStack.peek();
            if (topSuperCallChildInfo.getChildCalleeNodeLevel() == callGraphNode4CalleeStack.getHead()) {
                // 记录父类方法调用子类方法对应信息的栈顶元素，与方法调用节点栈出栈的级别相同，出栈
                superCallChildInfoStack.removeTop();
            }
        }

        // 当前处理的节点不是最下层节点，返回下一层处理，出栈
        callGraphNode4CalleeStack.removeTop();

        // 将调用方法列表中最后一条记录设置为入口方法并写入文件
        markMethodAsEntryAndWrite(methodCallLineData4EeList, callGraphWriter);
        return false;
    }

    // 处理父类方法调用子类方法的相关信息
    private MethodAndHash handleSuperCallChildInfo(ListAsStack<SuperCallChildInfo> superCallChildInfoStack,
                                                   int nodeLevel,
                                                   String calleeFullMethod,
                                                   String callerFullMethod,
                                                   String callerMethodReturnType,
                                                   String callType,
                                                   String callerMethodHash) {
        if (useNeo4j()) {
            return new MethodAndHash(callerFullMethod, callerMethodReturnType, callerMethodHash);
        }

        if (JavaCG2CallTypeEnum.CTE_SUPER_CALL_CHILD.getType().equals(callType)) {
            // 当前方法调用类型是父类调用子类方法，记录父类方法调用子类方法对应信息的栈入栈
            String calleeClassName = JavaCG2ClassMethodUtil.getClassNameFromMethod(calleeFullMethod);
            String calleeSimpleClassName = dbOperWrapper.querySimpleClassName(calleeClassName);
            SuperCallChildInfo superCallChildInfo = new SuperCallChildInfo(nodeLevel, calleeSimpleClassName, calleeClassName, calleeFullMethod);
            superCallChildInfoStack.push(superCallChildInfo);
            return new MethodAndHash(callerFullMethod, callerMethodReturnType, callerMethodHash);
        }

        // 获取子类的调用方法
        Pair<Boolean, MethodAndHash> pair = getSCCChildFullMethod(superCallChildInfoStack, callerFullMethod, callerMethodReturnType);
        if (Boolean.TRUE.equals(pair.getLeft())) {
            // 使用子类的调用方法
            return pair.getRight();
        }

        return new MethodAndHash(callerFullMethod, callerMethodReturnType, callerMethodHash);
    }

    /**
     * 获取子类的调用方法，若不满足则使用原始方法
     *
     * @param superCallChildInfoStack
     * @param callerFullMethod
     * @return left true: 使用子类的调用方法 false: 使用原始的调用方法
     * @return right: 子类的调用方法、方法HASH+长度
     */
    private Pair<Boolean, MethodAndHash> getSCCChildFullMethod(ListAsStack<SuperCallChildInfo> superCallChildInfoStack, String callerFullMethod, String callerMethodReturnType) {
        // 判断父类方法调用子类方法对应信息的栈是否有数据
        if (superCallChildInfoStack.isEmpty()) {
            return new ImmutablePair<>(Boolean.FALSE, null);
        }

        String callerMethodWithArgs = JACGClassMethodUtil.getMethodNameWithArgsFromFull(callerFullMethod);
        if (callerMethodWithArgs.startsWith(JavaCG2CommonNameConstants.METHOD_NAME_INIT)) {
            // 调用方法为构造函数，使用原始调用方法
            return new ImmutablePair<>(Boolean.FALSE, null);
        }

        String callerClassName = JavaCG2ClassMethodUtil.getClassNameFromMethod(callerFullMethod);
        String callerSimpleClassName = dbOperWrapper.querySimpleClassName(callerClassName);

        String sccChildFullMethod = null;
        String sccChildMethodHash = null;
        // 保存上一次处理的被调用唯一类名
        String lastChildCalleeSimpleClassName = null;
        // 对父类方法调用子类方法对应信息的栈，从栈顶往下遍历
        for (int i = superCallChildInfoStack.getHead(); i >= 0; i--) {
            SuperCallChildInfo superCallChildSInfo = superCallChildInfoStack.getElementAt(i);
            String childCalleeSimpleClassName = superCallChildSInfo.getChildCalleeSimpleClassName();

            if (lastChildCalleeSimpleClassName != null) {
                if (!jacgExtendsImplHandler.checkExtendsOrImplBySimple(lastChildCalleeSimpleClassName, childCalleeSimpleClassName)) {
                    // 当前已不是第一次处理，判断上次的子类是否为当前子类的父类，若是则可以继续处理，若否则结束循环
                    break;
                }
                logger.debug("继续处理子类 {} {}", lastChildCalleeSimpleClassName, childCalleeSimpleClassName);
            }
            lastChildCalleeSimpleClassName = childCalleeSimpleClassName;

            // 判断父类方法调用子类方法对应信息的栈的调用类（对应子类）是否为当前调用类的子类/实现类
            if (!jacgExtendsImplHandler.checkExtendsOrImplBySimple(callerSimpleClassName, childCalleeSimpleClassName)) {
                // 父类方法调用子类方法对应信息的栈的调用类（对应子类）不是当前被调用类的子类/实现类
                continue;
            }
            // 父类方法调用子类方法对应信息的栈的调用类为当前被调用类的子类
            String tmpSccChildFullMethod = JavaCG2ClassMethodUtil.formatFullMethodWithArgTypes(superCallChildSInfo.getChildCalleeClassName(), callerMethodWithArgs);

            // 判断子类方法是否有被调用方法
            String methodHash = dbOperWrapper.queryMethodHashByPrefix(childCalleeSimpleClassName, tmpSccChildFullMethod, callerMethodReturnType);
            if (methodHash != null) {
                // 子类方法存在，需要继续使用栈中的数据进行处理
                continue;
            }

            // 子类方法存在，使用子类方法
            sccChildFullMethod = tmpSccChildFullMethod;
            sccChildMethodHash = JACGClassMethodUtil.genMethodHashWithLen(sccChildFullMethod, callerMethodReturnType);
        }

        if (sccChildFullMethod != null) {
            logger.debug("替换子类的向上的方法调用 {} {} {}", callerFullMethod, sccChildFullMethod, callerMethodReturnType);
            // 使用子类对应的方法，返回子类方法及子类方法HASH+长度
            return new ImmutablePair<>(Boolean.TRUE, new MethodAndHash(sccChildFullMethod, callerMethodReturnType, sccChildMethodHash));
        }
        // 使用原始被调用方法
        return new ImmutablePair<>(Boolean.FALSE, null);
    }

    /**
     * 处理被忽略的方法
     *
     * @param callType
     * @param callerFullMethod
     * @param calleeFullMethod
     * @param actualCallerMethodHash
     * @param rawCallerMethodHash
     * @param callGraphNode4CalleeStack
     * @param enabled
     * @param methodCallId
     * @param callFlags
     * @return true: 当前方法需要忽略 false: 当前方法不需要忽略
     */
    private boolean handleIgnoredMethod(String callType,
                                        String callerFullMethod,
                                        String calleeFullMethod,
                                        String actualCallerMethodHash,
                                        String rawCallerMethodHash,
                                        ListAsStack<CallGraphNode4Callee> callGraphNode4CalleeStack,
                                        int enabled,
                                        int methodCallId,
                                        int callFlags) {
        /*
            判断是否需要忽略
            - 调用方法与被调用方法HASH相同时忽略（bridge方法调用）
            - 方法调用需要忽略
            - 当前方法调用被禁用
         */
        CallGraphNode4Callee callGraphNode4Callee = callGraphNode4CalleeStack.peek();
        if (actualCallerMethodHash.equals(callGraphNode4Callee.getCalleeMethodHash()) ||
                ignoreCurrentMethodCall(callType, callerFullMethod, calleeFullMethod, callFlags) ||
                !JavaCG2YesNoEnum.isYes(enabled)) {
            // 当前记录需要忽略
            // 更新当前处理节点的调用方方法HASH
            callGraphNode4Callee.setCallerMethodHash(rawCallerMethodHash);

            if (!JavaCG2YesNoEnum.isYes(enabled)) {
                // 记录被禁用的方法调用
                recordDisabledMethodCall(methodCallId, callType);
            }
            return true;
        }
        return false;
    }

    /**
     * 检查是否出现循环调用
     *
     * @param callGraphNode4CalleeStack
     * @param callerMethodHash
     * @param callerFullMethod
     * @return null: 未出现循环调用，非null: 出现循环调用，值为发生循环调用的层级
     */
    private Integer checkCycleCall(ListAsStack<CallGraphNode4Callee> callGraphNode4CalleeStack,
                                   String callerMethodHash,
                                   String callerFullMethod) {
        /*
            应该根据当前找到的callerMethodHash，从列表中找到calleeMethodHash相同的节点，以这一层级作为被循环调用的层级

            node4CalleeList中的示例
            层级:    ee   er
            [0]:    a <- b
            [1]:    b <- c
            [2]:    c <- d
            [3]:    d <- a

            第3层级: er: a，根据ee为a，找到第0层级
         */
        // 循环调用的日志信息
        StringBuilder cycleCallLogInfo = new StringBuilder();

        Integer cycleCallLevel = null;
        for (int i = callGraphNode4CalleeStack.getHead(); i >= 0; i--) {
            CallGraphNode4Callee callGraphNode4Callee = callGraphNode4CalleeStack.getElementAt(i);
            if (callerMethodHash.equals(callGraphNode4Callee.getCalleeMethodHash())) {
                // 找到循环调用
                cycleCallLevel = i;
                break;
            }
        }

        // 每个层级的调用方法遍历完之后的处理
        if (cycleCallLevel != null) {
            // 显示被循环调用的信息
            cycleCallLogInfo.append(JACGCallGraphFileUtil.genCycleCallFlag(cycleCallLevel))
                    .append(" ")
                    .append(callerFullMethod);
            // 记录循环调用信息
            for (int i = callGraphNode4CalleeStack.getHead(); i >= 0; i--) {
                CallGraphNode4Callee callGraphNode4Callee = callGraphNode4CalleeStack.getElementAt(i);
                if (cycleCallLogInfo.length() > 0) {
                    cycleCallLogInfo.append("\n");
                }
                cycleCallLogInfo.append(JACGCallGraphFileUtil.genOutputLevelFlag(i))
                        .append(" ")
                        .append(callGraphNode4Callee.getCalleeFullMethod());
            }
            // 环调用日志降级为DEBUG（大库全量生成实测：密集图（如AOP代理链）上环检测日志量与边数同阶，INFO级别会写爆磁盘——2026-10-08实测38GB）
            logger.debug("找到循环调用的方法\n{}", cycleCallLogInfo);
        }

        return cycleCallLevel;
    }

    // 将调用方法列表中最后一条记录设置为入口方法并写入文件
    private void markMethodAsEntryAndWrite(List<MethodCallLineData4Ee> methodCallLineData4EeList, BufferedWriter callGraphWriter) throws IOException {
        if (JavaCG2Util.isCollectionEmpty(methodCallLineData4EeList)) {
            return;
        }

        StringBuilder callGraphInfo = callGraphWriteToFile ? new StringBuilder() : null;
        // 记录所有的调用方法
        int callerMethodListSize = methodCallLineData4EeList.size();
        for (int i = 0; i < callerMethodListSize; i++) {
            MethodCallLineData4Ee methodCallLineData4Ee = methodCallLineData4EeList.get(i);
            if (i == callerMethodListSize - 1) {
                // 对入口方法设置标志
                methodCallLineData4Ee.setEntryMethod(true);
            }
            String lineData = genMethodCallLineStr(methodCallLineData4Ee);
            if (callGraphInfo != null) {
                // 生成方法完整调用链每行数据字符串
                callGraphInfo.append(lineData).append(JavaCG2Constants.NEW_LINE);
            }
        }
        if (callGraphInfo != null) {
            long fileWriteStartTime = System.nanoTime();
            callGraphWriter.write(callGraphInfo.toString());
            queryStats.recordFileWrite(System.nanoTime() - fileWriteStartTime);
        }
        methodCallLineData4EeList.clear();
    }

    // 查询当前节点的一个上层调用方法
    private WriteDbData4MethodCall queryOneCallerMethod(CallGraphNode4Callee callGraphNode4Callee) {
        // 优先从批量缓存中取（不发起DB查询）
        CallerBatchCache batchCache = callGraphNode4Callee.getCallerBatchCache();
        WriteDbData4MethodCall cached = nextFromBatchCache(batchCache, callGraphNode4Callee);
        if (cached != null) {
            return cached;
        }

        // 缓存耗尽且已知无更多数据（上次批次返回不满）——直接返回null，不发起DB查询（消除空结果查询）
        if (batchCache.isNoMore()) {
            return null;
        }

        if (batchCache.isNeverQueried() && !calleeMethodHashWithEdgeSet.contains(callGraphNode4Callee.getCalleeMethodHash())) {
            // 当前方法无任何上层调用边（无调用方）——预判无数据，不发DB查询（消除空结果首查询）
            batchCache.markNoMore();
            return null;
        }

        // 缓存耗尽但可能还有数据——发起批量DB查询（一次取BATCH_SIZE条，替代逐条查询）
        long queryStartTime = System.nanoTime();
        String sql = chooseQueryByCalleeMethodBatchSql(callGraphNode4Callee.getCallerMethodHash());
        List<WriteDbData4MethodCall> batch;
        if (callGraphNode4Callee.getCallerMethodHash() == null) {
            // 第一次查询
            batch = dbOperator.queryList(sql, WriteDbData4MethodCall.class, callGraphNode4Callee.getCalleeMethodHash());
        } else {
            // 不是第一次查询
            batch = dbOperator.queryList(sql, WriteDbData4MethodCall.class, callGraphNode4Callee.getCalleeMethodHash(), callGraphNode4Callee.getCallerMethodHash());
        }
        queryStats.recordQuery(callGraphNode4Callee.getCalleeMethodHash(), System.nanoTime() - queryStartTime, JavaCG2Util.isCollectionEmpty(batch));

        // 设置批量缓存（批次不满时自动标记noMore）
        batchCache.setBatch(batch, CALLER_QUERY_BATCH_SIZE);
        return nextFromBatchCache(batchCache, callGraphNode4Callee);
    }

    // 从批量缓存中取下一条"调用方方法HASH与当前节点已消费的不相同"的边
    // 保持与原逐条查询一致的语义：分页条件 caller_method_hash > 上次已消费HASH 会跳过同HASH的重复边（同一调用方在多个调用位置的边仅处理第一条）
    // 批量查询结果按 caller_method_hash 排序，同HASH的边相邻，因此跳过与节点当前callerMethodHash相同的边即可
    private WriteDbData4MethodCall nextFromBatchCache(CallerBatchCache batchCache, CallGraphNode4Callee callGraphNode4Callee) {
        WriteDbData4MethodCall row;
        while ((row = batchCache.next()) != null) {
            String lastCallerMethodHash = callGraphNode4Callee.getCallerMethodHash();
            if (lastCallerMethodHash == null || !lastCallerMethodHash.equals(row.getCallerMethodHash())) {
                // 与已消费的调用方HASH不同（或尚未消费过），返回这条边
                return row;
            }
            // 与已消费的调用方HASH相同——原逐条查询会跳过，这里同样跳过
        }
        return null;
    }

    // 一次性加载有上层调用边的被调用方法HASH集合（走 idx_mc_hash 索引覆盖扫描）
    // 用于生成过程中的无调用方方法预判：不在集合中的方法无任何入边，可跳过注定为空的批量首查询
    private boolean loadCalleeMethodHashWithEdgeSet() {
        String sql = "select distinct " + DC.MC_CALLEE_METHOD_HASH + " from " +
                DbTableInfoEnum.DTIE_METHOD_CALL.getTableName(dbOperator.getAppName(), dbOperator.getTableSuffix());
        List<String> calleeMethodHashList = dbOperator.queryListOneColumn(sql, String.class);
        if (calleeMethodHashList == null) {
            logger.error("查询有上层调用边的被调用方法HASH失败");
            return false;
        }
        calleeMethodHashWithEdgeSet = new HashSet<>(calleeMethodHashList.size());
        calleeMethodHashWithEdgeSet.addAll(calleeMethodHashList);
        logger.info("加载有上层调用边的被调用方法HASH数量 {}", calleeMethodHashWithEdgeSet.size());
        return true;
    }

    // 确定批量查询调用方使用的SQL语句（limit BATCH_SIZE 替代 limit 1）
    // 排序键补充 call_type、call_id（与索引 idx_mc_hash 的列顺序及主键一致）：
    // H2 对 order by caller_method_hash 的同HASH重复边，limit 1 与 limit 100 两种查询形态返回的首行可能不同（实测不同），
    // 显式指定完整排序键后结果顺序确定，且与原 limit 1 逐条查询选取的边一致（同HASH重复边中取索引顺序的第一条）
    private String chooseQueryByCalleeMethodBatchSql(String callerMethodHash) {
        if (callerMethodHash == null) {
            // 第一次查询
            SqlKeyEnum sqlKeyEnum = SqlKeyEnum.MC_QUERY_CALLER_BATCH1;
            String sql = dbOperWrapper.getCachedSql(sqlKeyEnum);
            if (sql == null) {
                sql = "select " + chooseCallerColumns() +
                        " from " + DbTableInfoEnum.DTIE_METHOD_CALL.getTableName() +
                        " where " + DC.MC_CALLEE_METHOD_HASH + " = ?" +
                        " order by " + DC.MC_CALLER_METHOD_HASH + ", " + DC.MC_CALL_TYPE + ", " + DC.MC_CALL_ID +
                        " limit " + CALLER_QUERY_BATCH_SIZE;
                sql = dbOperWrapper.cacheSql(sqlKeyEnum, sql);
            }
            return sql;
        }
        // 不是第一次查询
        SqlKeyEnum sqlKeyEnum = SqlKeyEnum.MC_QUERY_CALLER_BATCH2;
        String sql = dbOperWrapper.getCachedSql(sqlKeyEnum);
        if (sql == null) {
            sql = "select " + chooseCallerColumns() +
                    " from " + DbTableInfoEnum.DTIE_METHOD_CALL.getTableName() +
                    " where " + DC.MC_CALLEE_METHOD_HASH + " = ?" +
                    " and " + DC.MC_CALLER_METHOD_HASH + " > ?" +
                    " order by " + DC.MC_CALLER_METHOD_HASH + ", " + DC.MC_CALL_TYPE + ", " + DC.MC_CALL_ID +
                    " limit " + CALLER_QUERY_BATCH_SIZE;
            sql = dbOperWrapper.cacheSql(sqlKeyEnum, sql);
        }
        return sql;
    }

    // 确定通过调用方法进行查询使用的SQL语句
    private String chooseQueryByCalleeMethodSql(String callerMethodHash) {
        if (callerMethodHash == null) {
            // 第一次查询
            SqlKeyEnum sqlKeyEnum = SqlKeyEnum.MC_QUERY_ONE_CALLER1;
            String sql = dbOperWrapper.getCachedSql(sqlKeyEnum);
            if (sql == null) {
                // 确定查询被调用关系时所需字段
                sql = "select " + chooseCallerColumns() +
                        " from " + DbTableInfoEnum.DTIE_METHOD_CALL.getTableName() +
                        " where " + DC.MC_CALLEE_METHOD_HASH + " = ?" +
                        " order by " + DC.MC_CALLER_METHOD_HASH +
                        " limit 1";
                sql = dbOperWrapper.cacheSql(sqlKeyEnum, sql);
            }
            return sql;
        }

        // 不是第一次查询
        SqlKeyEnum sqlKeyEnum = SqlKeyEnum.MC_QUERY_ONE_CALLER2;
        String sql = dbOperWrapper.getCachedSql(sqlKeyEnum);
        if (sql == null) {
            // 确定查询被调用关系时所需字段
            sql = "select " + chooseCallerColumns() +
                    " from " + DbTableInfoEnum.DTIE_METHOD_CALL.getTableName() +
                    " where " + DC.MC_CALLEE_METHOD_HASH + " = ?" +
                    " and " + DC.MC_CALLER_METHOD_HASH + " > ?" +
                    " order by " + DC.MC_CALLER_METHOD_HASH +
                    " limit 1";
            sql = dbOperWrapper.cacheSql(sqlKeyEnum, sql);
        }
        return sql;
    }

    // 生成调用方法信息（包含方法注解信息等）
    private String genCallerInfo(MethodCallLineData4Ee methodCallLineData4Ee) {
        String actualCallerFullMethod = methodCallLineData4Ee.getActualFullMethod();
        String callerClassName = JavaCG2ClassMethodUtil.getClassNameFromMethod(actualCallerFullMethod);
        String callerSimpleClassName = dbOperWrapper.querySimpleClassName(callerClassName);

        // 使用线程内复用的StringBuilder（微基准实测复用相对每行新建提速约3倍，行构造占任务耗时约15%）
        StringBuilder callerInfo = getReusableLineStringBuilder();
        callerInfo.append(JACGCallGraphFileUtil.genOutputPrefix(methodCallLineData4Ee.getMethodCallLevel()));

        if (OutputDetailEnum.ODE_0 == outputDetailEnum) {
            // # 0: 展示 完整类名+方法名+方法参数+返回类型
            callerInfo.append(JavaCG2ClassMethodUtil.genFullMethodWithReturnType(actualCallerFullMethod, methodCallLineData4Ee.getMethodReturnType()));
        } else if (OutputDetailEnum.ODE_1 == outputDetailEnum) {
            // # 1: 展示 完整类名+方法名+方法参数
            callerInfo.append(actualCallerFullMethod);
        } else if (OutputDetailEnum.ODE_2 == outputDetailEnum) {
            // # 2: 展示 完整类名+方法名
            String callerMethodName = JavaCG2ClassMethodUtil.getMethodNameFromFull(actualCallerFullMethod);
            callerInfo.append(JACGClassMethodUtil.genClassAndMethodName(callerClassName, callerMethodName));
        } else {
            // # 3: 展示 简单类名（对于同名类展示完整类名）+方法名
            String callerMethodName = JavaCG2ClassMethodUtil.getMethodNameFromFull(actualCallerFullMethod);
            callerInfo.append(JACGClassMethodUtil.genClassAndMethodName(callerSimpleClassName, callerMethodName));
        }

        if (!useNeo4j()) {
            // 添加方法注解信息
            getMethodAnnotationInfo(callerInfo, methodCallLineData4Ee);
        }

        if (methodCallLineData4Ee.getMethodCallLevel() != JACGConstants.CALL_GRAPH_METHOD_LEVEL_START) {
            // 非起始方法，显示调用方代码行号
            callerInfo.append(JavaCG2Constants.FLAG_TAB)
                    .append(JavaCG2Constants.FLAG_LEFT_BRACKET)
                    .append(callerSimpleClassName)
                    .append(JavaCG2Constants.FLAG_COLON)
                    .append(methodCallLineData4Ee.getCallerLineNumber())
                    .append(JavaCG2Constants.FLAG_RIGHT_BRACKET);
        }

        Integer callFlags = methodCallLineData4Ee.getCallFlags();
        int methodCallId = methodCallLineData4Ee.getMethodCallId();
        if (!useNeo4j()) {
            // 添加方法调用业务功能数据，调用方法HASH使用原始的
            if (!addBusinessData(methodCallId, callFlags, methodCallLineData4Ee.getRawMethodHash(), callerInfo, methodCallLineData4Ee)) {
                return null;
            }
            String callType = methodCallLineData4Ee.getCallType();
            // 为方法调用信息增加是否在其他线程执行标志
            addRunInOtherThread(callerInfo, methodCallId, callType, methodCallLineData4Ee);

            // 为方法调用信息增加是否在事务中执行标志
            addRunInSpringTransaction(callerInfo, methodCallId, callType, methodCallLineData4Ee);
        }

        // 添加循环调用标志
        if (methodCallLineData4Ee.getCycleCallLevel() != null) {
            callerInfo.append(JavaCG2Constants.FLAG_TAB).append(JACGCallGraphFileUtil.genCycleCallFlag(methodCallLineData4Ee.getCycleCallLevel()));
        }
        return callerInfo.toString();
    }

    // 确定查询被调用关系时所需字段
    private String chooseCallerColumns() {
        return JACGSqlUtil.joinColumns(
                DC.MC_CALL_ID,
                DC.MC_CALL_TYPE,
                DC.MC_ENABLED,
                DC.MC_CALLER_METHOD_HASH,
                DC.MC_CALLER_FULL_METHOD,
                DC.MC_CALLER_SIMPLE_CLASS_NAME,
                DC.MC_CALLER_LINE_NUMBER,
                DC.MC_CALLER_RETURN_TYPE,
                DC.MC_CALL_FLAGS
        );
    }

    // 打印存在一对多的方法调用，自定义处理
    @Override
    protected void printMultiMethodCallCustom(String callerMethodHash, MarkdownWriter markdownWriter) throws IOException {
        SqlKeyEnum sqlKeyEnum = SqlKeyEnum.MC_QUERY_ALL_CALLER;
        String sql = dbOperWrapper.getCachedSql(sqlKeyEnum);
        if (sql == null) {
            sql = "select distinct(" + DC.MC_CALLER_FULL_METHOD + ")" +
                    " from " + DbTableInfoEnum.DTIE_METHOD_CALL.getTableName() +
                    " where " + DC.MC_CALLEE_METHOD_HASH + " = ?" +
                    " order by " + DC.MC_CALLER_FULL_METHOD;
            sql = dbOperWrapper.cacheSql(sqlKeyEnum, sql);
        }

        List<String> list = dbOperator.queryListOneColumn(sql, String.class, callerMethodHash);
        if (list == null) {
            logger.error("查询所有的调用方法失败 {}", callerMethodHash);
            return;
        }

        if (list.size() <= 1) {
            return;
        }

        markdownWriter.addListWithNewLine(DC.MC_CALLEE_METHOD_HASH);
        markdownWriter.addLineWithNewLine(callerMethodHash);
        markdownWriter.addListWithNewLine(DC.MC_CALLER_FULL_METHOD + "（调用方法）");
        markdownWriter.addCodeBlock();
        for (String callerMethod : list) {
            markdownWriter.addLine(callerMethod);
        }
        markdownWriter.addCodeBlock();
    }

    // 生成方法完整调用链每行数据字符串
    @Override
    protected String genMethodCallLineStr(MethodCallLineData methodCallLineData) {
        MethodCallLineData4Ee methodCallLineData4Ee = (MethodCallLineData4Ee) methodCallLineData;
        long rowGenStartTime = System.nanoTime();
        String callerMethodInfo = genCallerInfo(methodCallLineData4Ee);
        queryStats.recordRowGen(System.nanoTime() - rowGenStartTime);
        if (methodCallLineData4Ee.isEntryMethod()) {
            return callerMethodInfo + JACGConstants.CALLEE_FLAG_ENTRY;
        }
        return callerMethodInfo;
    }

    /**
     * 获取内存中保存的所有方法完整调用链当前行的数据，包含起始方法的信息
     * 因此实际调用链的数量需要减一
     *
     * @return
     */
    public Map<String, List<MethodCallLineData4Ee>> getAllMethodCallLineData4EeMap() {
        if (!callGraphReturnInMemory) {
            throw new JavaCG2RuntimeException(String.format("仅当 %s=%s 时才允许使用当前方法", ConfigKeyEnum.CKE_CALL_GRAPH_RETURN_IN_MEMORY.getKey(), Boolean.TRUE));
        }
        return Collections.unmodifiableMap(allMethodCallLineData4EeMap);
    }
}
