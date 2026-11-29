package com.adrninistrator.jacg.util;

import com.adrninistrator.jacg.common.JACGConstants;
import com.adrninistrator.jacg.dto.callline.CallGraphLineParsed;
import com.adrninistrator.jacg.dto.method.MethodDetail;
import com.adrninistrator.jacg.handler.dto.businessdata.BaseBusinessData;
import com.adrninistrator.javacg2.common.JavaCG2Constants;
import com.adrninistrator.javacg2.exceptions.JavaCG2RuntimeException;
import com.adrninistrator.javacg2.markdown.MarkdownConstants;
import com.adrninistrator.javacg2.util.JavaCG2Util;
import org.apache.commons.lang3.StringUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.File;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.concurrent.ConcurrentHashMap;

/**
 * @author adrninistrator
 * @date 2022/8/24
 * @description: 用于处理生成的调用链文件的工具类
 */
public class JACGCallGraphFileUtil {
    private static final Logger logger = LoggerFactory.getLogger(JACGCallGraphFileUtil.class);

    // 方法完整调用链文件中，代表方法调用第0层级的标志
    private static final String CALL_FLAG_LEVEL_0 = JACGConstants.FLAG_LEFT_PARENTHESES + "0" + JACGConstants.FLAG_RIGHT_PARENTHESES;

    // 文件名结尾的合法扩展名（1~5个字母或数字，如.txt/.md/.json）
    private static final java.util.regex.Pattern FILE_NAME_EXT_PATTERN = java.util.regex.Pattern.compile("\\.[A-Za-z0-9]{1,5}$");

    // 是否支持长路径的探测结果缓存（null代表还未探测）
    private static volatile Boolean longPathSupported;

    /*
        获取输出文件完整路径长度上限
        主文件名（无标志）预留 !empty 重命名后缀6、_json子目录6、安全余量；带标志的文件名仅留安全余量2
     */
    public static int getOutputFilePathCap(boolean mainFile) {
        if (isLongPathSupported()) {
            // 支持长路径：使用实测安全值（实测324字符路径可创建、334失败）
            return JACGConstants.MAX_OUTPUT_FILE_PATH_LENGTH - (mainFile ? 8 : 2);
        }
        // 不支持长路径：按Windows MAX_PATH(260)计算
        return 260 - (mainFile ? 8 : 2);
    }

    // 是否支持超过Windows MAX_PATH(260)的长路径（结果缓存，首次调用时探测一次）
    private static boolean isLongPathSupported() {
        Boolean supported = longPathSupported;
        if (supported != null) {
            return supported;
        }
        synchronized (JACGCallGraphFileUtil.class) {
            if (longPathSupported != null) {
                return longPathSupported;
            }
            longPathSupported = detectLongPathSupport();
            logger.info("长路径支持探测结果: {}", longPathSupported);
            return longPathSupported;
        }
    }

    // 在系统临时目录创建一个超过MAX_PATH(260)的文件，探测当前环境是否支持长路径
    private static boolean detectLongPathSupport() {
        File tempDir = new File(System.getProperty("java.io.tmpdir"));
        String probeFileName = "_jacg_long_path_probe_" + System.nanoTime() + "_";
        // 使完整路径长度达到270（超过260，低于长路径环境实测可创建的324）
        int nameLength = 270 - tempDir.getPath().length() - 1 - probeFileName.length() - JavaCG2Constants.EXT_TXT.length();
        if (nameLength < 1) {
            // 临时目录路径过长，无法构造有效探测文件名，按不支持长路径处理
            return false;
        }
        StringBuilder stringBuilder = new StringBuilder(probeFileName);
        for (int i = 0; i < nameLength; i++) {
            stringBuilder.append('x');
        }
        File probeFile = new File(tempDir, stringBuilder.toString() + JavaCG2Constants.EXT_TXT);
        try {
            Files.createFile(probeFile.toPath());
            return probeFile.exists();
        } catch (Exception e) {
            return false;
        } finally {
            if (!probeFile.delete()) {
                probeFile.deleteOnExit();
            }
        }
    }

    private static final Map<Integer, String> OUTPUT_FLAG_MAP = new ConcurrentHashMap<>();

    /**
     * 判断调用链搜索结果文件中指定行是否为序号对应的行，以#开头
     *
     * @param line 文件行内容
     * @return
     */
    public static boolean isDataSeqLine(String line) {
        return StringUtils.startsWith(line, MarkdownConstants.FLAG_TITLE) && StringUtils.contains(line, JACGConstants.FLAG_MD_LINE_NUMBER);
    }

    /**
     * 调用链搜索结果文件中序号对应行的序号值
     *
     * @param line 文件行内容
     * @return
     */
    public static int getDataSeqFromLine(String line) {
        String dataSeq = StringUtils.substringBetween(line, MarkdownConstants.FLAG_SPACE, MarkdownConstants.FLAG_DOT);
        if (!JavaCG2Util.isNumStr(dataSeq)) {
            throw new JavaCG2RuntimeException("方法调用行内容非法 " + line);
        }
        return Integer.parseInt(dataSeq);
    }

    /**
     * 判断方法完整调用链文件中指定行是否为调用链对应的行
     * （或者是判断调用堆栈文件中指定行是否为调用堆栈对应的行）
     *
     * @param line
     * @return
     */
    public static boolean isCallGraphLine(String line) {
        return StringUtils.startsWith(line, JACGConstants.FLAG_LEFT_PARENTHESES);
    }

    /**
     * 判断是否为markdown的代码行
     *
     * @param line
     * @return
     */
    public static boolean isMarkdownCodeLine(String line) {
        return StringUtils.startsWith(line, MarkdownConstants.FLAG_CODE);
    }

    /**
     * 生成方法对应的调用链文件名
     * 格式： {完整或简单类名}@{方法名}@{方法HASH+长度}
     *
     * @param simpleClassName 完整或简单类名
     * @param methodName      方法名
     * @param methodHash      方法HASH+长度
     * @return
     */
    public static String genCallGraphMethodFileName(String simpleClassName, String methodName, String methodHash) {
        return simpleClassName + JACGConstants.FLAG_AT +
                JACGClassMethodUtil.genSafeMethodName(methodName) + JACGConstants.FLAG_AT +
                methodHash;
    }

    /**
     * 生成内容为空的调用链文件名
     * 格式： {完整或简单类名}@{方法名}
     *
     * @param simpleClassName 完整或简单类名
     * @param methodName      方法名
     * @return
     */
    public static String genEmptyCallGraphFileName(String simpleClassName, String methodName) {
        return simpleClassName + JACGConstants.FLAG_AT + JACGClassMethodUtil.genSafeMethodName(methodName) + JACGConstants.EMPTY_TXT;
    }

    /**
     * 生成代表任务中指定的类或方法不存在的文件
     * 格式： {完整或简单类名}@{任务中指定的方法名}
     *
     * @param simpleClassName 完整或简单类名
     * @param methodName      方法名
     * @return
     */
    public static String genNotFoundGraphFileName(String simpleClassName, String methodName) {
        return simpleClassName + JACGConstants.FLAG_AT + JACGClassMethodUtil.genSafeMethodName(methodName) + JACGConstants.NOT_FOUND_TXT;
    }

    /**
     * 生成代表任务中指定的类或方法不存在的文件
     * 格式： {完整或简单类名}@{任务中指定的方法名}
     *
     * @param taskInfo 任务中指定的类或方法信息
     * @return
     */
    public static String genNotFoundGraphFileName(String taskInfo) {
        return JACGClassMethodUtil.genSafeMethodName(taskInfo) + JACGConstants.NOT_FOUND_TXT;
    }

    /**
     * 限制调用链输出文件名的长度，避免文件完整路径超过Windows MAX_PATH（260）导致文件创建失败
     * <p>
     * 完整路径长度上限：主文件名取 MAX_OUTPUT_FILE_PATH_LENGTH（252，已含 !empty 重命名、_json 子目录及安全余量）；
     * 带 !empty / !not_found 标志的文件名取 MAX_OUTPUT_FILE_PATH_LENGTH_MARKER（258，不再追加后缀）
     * 输入文件名不包含扩展名时（主文件名由调用处在其后追加.txt），预留 .txt 的长度
     * <p>
     * 仅当文件名超过计算出的长度上限时才处理，未超长时原样返回，对现有正常长度的文件名无影响。
     * 超长时进行确定性缩短，规则如下：
     * - 保留文件名第1列（类名）与最后1列（方法HASH+长度）不被截断，@分隔的列数不变，保证 getMethodHashFromFileName() 等按列解析的逻辑不受影响
     * - 在中间列（方法签名）内截断，追加 ~{原文件名的短HASH}（8位十六进制），保证缩短后的文件名仍然唯一
     * - 保留文件扩展名与 !empty / !not_found 标志
     * - 假如类名列自身超长（极端场景），回退为 短HASH+标志+扩展名 的最短形式
     *
     * @param fileName      文件名（不含输出目录，可包含扩展名）
     * @param outputDirPath 输出目录路径（文件名之前的目录部分，可为空；不需要以分隔符结尾）
     * @return 未超长时返回原文件名；超长时返回缩短后的文件名
     */
    public static String limitCallGraphFileNameLength(String fileName, String outputDirPath) {
        if (StringUtils.isBlank(fileName)) {
            return fileName;
        }

        /*
            分离扩展名（仅识别结尾的合法扩展名，如.txt/.md/.json，避免方法签名或类名中的.被误判）
            输入文件名不包含扩展名时（主文件名由调用处在其后追加.txt），需要按.txt的长度预留
         */
        String ext = "";
        java.util.regex.Matcher extMatcher = FILE_NAME_EXT_PATTERN.matcher(fileName);
        if (extMatcher.find()) {
            ext = extMatcher.group();
        }
        String nameWithoutExt = ext.isEmpty() ? fileName : fileName.substring(0, fileName.length() - ext.length());

        // 分离 !empty / !not_found 标志（位于扩展名之前）
        String marker = "";
        if (StringUtils.endsWith(nameWithoutExt, JACGConstants.FLAG_EMPTY)) {
            marker = JACGConstants.FLAG_EMPTY;
            nameWithoutExt = nameWithoutExt.substring(0, nameWithoutExt.length() - marker.length());
        } else if (StringUtils.endsWith(nameWithoutExt, JACGConstants.FLAG_NOT_FOUND)) {
            marker = JACGConstants.FLAG_NOT_FOUND;
            nameWithoutExt = nameWithoutExt.substring(0, nameWithoutExt.length() - marker.length());
        }

        /*
            完整路径长度上限：通过运行时探测确定
            - 探测到支持长路径（现代Windows开启LongPathsEnabled等）：取实测安全值324（实测324可创建、334失败），避免把本可正常创建的文件名误判为超长
            - 未探测到（传统MAX_PATH 260环境）：主文件名取252（留 !empty 重命名后缀6、_json 子目录6、安全余量），带标志的文件名取258（不再追加后缀）
            完整路径 = 输出目录 + 1个分隔符 + 文件名（输入不含扩展名时，调用处之后还要追加.txt）
         */
        int dirLength = StringUtils.isEmpty(outputDirPath) ? 0 : outputDirPath.length() + 1;
        int assumedExtLength = ext.isEmpty() ? JavaCG2Constants.EXT_TXT.length() : 0;
        int maxPathLength = getOutputFilePathCap(StringUtils.isEmpty(marker));
        // 缩短后返回的文件名长度上限
        int maxFileNameLength = maxPathLength - dirLength - assumedExtLength;
        if (fileName.length() <= maxFileNameLength) {
            // 未超长，不需要处理
            return fileName;
        }

        // 原文件名的短HASH，用于保证缩短后的文件名唯一
        String shortHash = genShortHash(fileName);

        /*
            保留文件名的最后1列（@分隔，即方法HASH+长度）不截断
            带 !empty / !not_found 标志的文件名不存在按列解析的需要，不需要保留最后1列
            通过 getMethodHashFromFileName() 解析文件名时，要求@分隔后列数为1或3，见对应方法说明
         */
        int lastIndexAt = nameWithoutExt.lastIndexOf(JACGConstants.FLAG_AT);
        String lastColumn = (StringUtils.isEmpty(marker) && lastIndexAt >= 0) ? nameWithoutExt.substring(lastIndexAt) : "";

        // 计算截断后的前缀长度（返回的文件名 = 前缀 + ~短HASH + 最后1列 + 标志 + 扩展名，长度不超过maxFileNameLength）
        int hashPartLength = JACGConstants.FLAG_SHORTENED_FILE_NAME.length() + JACGConstants.SHORTENED_FILE_NAME_HASH_LENGTH;
        int cutLength = maxFileNameLength - ext.length() - marker.length() - hashPartLength - lastColumn.length();
        if (StringUtils.isEmpty(marker) && lastIndexAt >= 0 && cutLength > lastIndexAt) {
            // 不带标志的文件名需要保留最后1列（方法HASH+长度），截断点需要落在最后1列之前
            cutLength = lastIndexAt;
        }
        if (cutLength < 1) {
            // 长度上限太小（输出目录过长），或类名列自身超长，使用最短形式
            logger.info("文件名超过长度上限，使用最短形式 原文件名长度 {} 上限 {} {}", fileName.length(), maxFileNameLength, fileName);
            return shortHash + lastColumn + marker + ext;
        }
        int firstIndexAt = nameWithoutExt.indexOf(JACGConstants.FLAG_AT);
        if (firstIndexAt >= 0 && cutLength <= firstIndexAt) {
            // 截断点会落在第1列（类名）内，不满足按列解析的要求，使用最短形式
            logger.info("文件名超过长度上限，截断点会落在类名列内，使用最短形式 原文件名长度 {} 上限 {} {}", fileName.length(), maxFileNameLength, fileName);
            return shortHash + lastColumn + marker + ext;
        }

        String newFileName = nameWithoutExt.substring(0, cutLength) + JACGConstants.FLAG_SHORTENED_FILE_NAME + shortHash + lastColumn + marker + ext;
        logger.info("文件名超过长度上限，已缩短并追加短HASH 原文件名长度 {} 上限 {} 新文件名 {}", fileName.length(), maxFileNameLength, newFileName);
        return newFileName;
    }

    // 生成字符串的短HASH（8位十六进制，取MD5前4字节），用于缩短后的文件名保证唯一
    private static String genShortHash(String data) {
        try {
            MessageDigest messageDigest = MessageDigest.getInstance("MD5");
            byte[] digest = messageDigest.digest(data.getBytes(StandardCharsets.UTF_8));
            StringBuilder stringBuilder = new StringBuilder(JACGConstants.SHORTENED_FILE_NAME_HASH_LENGTH);
            for (int i = 0; i < 4; i++) {
                stringBuilder.append(String.format("%02x", digest[i]));
            }
            return stringBuilder.toString();
        } catch (NoSuchAlgorithmException e) {
            logger.error("生成短HASH失败 ", e);
            throw new JavaCG2RuntimeException("生成短HASH失败");
        }
    }

    /**
     * 判断是否代表空的调用链文件
     *
     * @param fileName 文件名
     * @return
     */
    public static boolean isEmptyCallGraphFileName(String fileName) {
        return StringUtils.endsWith(fileName, JACGConstants.EMPTY_MD);
    }

    /**
     * 判断是否代表方法不存在的调用链文件
     *
     * @param fileName 文件名
     * @return
     */
    public static boolean isNotFoundCallGraphFileName(String fileName) {
        return StringUtils.endsWith(fileName, JACGConstants.NOT_FOUND_MD);
    }

    /**
     * 从方法对应的调用链文件路径，获取方法HASH+长度
     *
     * @param fileName
     * @return
     */
    public static String getMethodHashFromFileName(String fileName) {
        if (fileName == null) {
            return null;
        }

        String fileNameWithOutExt = JACGFileUtil.getFileNameWithOutExt(fileName);
        // 以下文件名的格式，见RunnerGenAllGraph4Caller.handleOneTask()方法
        String[] array = StringUtils.splitPreserveAllTokens(fileNameWithOutExt, JACGConstants.FLAG_AT);
        if (array.length == JACGConstants.CALL_GRAPH_FILE_NAME_COLUMNS_1) {
            return fileNameWithOutExt;
        }
        if (array.length == JACGConstants.CALL_GRAPH_FILE_NAME_COLUMNS_3) {
            return array[2];
        }
        logger.error("调用堆栈文件名使用{}分隔后，列数不符合预期 {} {}", JACGConstants.FLAG_AT, array.length, fileName);
        return null;
    }

    /**
     * 从方法对应的调用链文件名中获取对应的类名
     *
     * @param fileName
     * @return
     */
    public static String getClassNameFromMethodFileName(String fileName) {
        if (fileName == null) {
            return null;
        }
        // 文件名使用@分隔后，类名在第1列
        return StringUtils.substringBefore(fileName, JACGConstants.FLAG_AT);
    }

    /**
     * 生成结果文件中的级别空格标志
     * 按照级别数量增加空格
     *
     * @param level
     * @return
     */
    public static String genOutputLevelSpaceFlag(int level) {
        if (level < 0) {
            throw new JavaCG2RuntimeException("指定的方法级别非法 " + level);
        }
        if (level == 0) {
            return "";
        }
        return OUTPUT_FLAG_MAP.computeIfAbsent(level, k -> StringUtils.repeat(JACGConstants.OUTPUT_SPLIT_FLAG, k));
    }

    /**
     * 生成结果文件中的级别标志
     *
     * @param level
     * @return
     */
    public static String genOutputLevelFlag(int level) {
        return JACGConstants.FLAG_LEFT_PARENTHESES + level + JACGConstants.FLAG_RIGHT_PARENTHESES;
    }

    /**
     * 生成输出文件前缀，包含了当前方法的调用层级
     *
     * @param level
     * @return
     */
    public static String genOutputPrefix(int level) {
        return genOutputLevelFlag(level) + JavaCG2Constants.FLAG_HASHTAG + genOutputLevelSpaceFlag(level);
    }

    /**
     * 生成循环调用标志
     *
     * @param cycleCallLevel
     * @return
     */
    public static String genCycleCallFlag(int cycleCallLevel) {
        return String.format(JACGConstants.CALL_FLAG_CYCLE, cycleCallLevel);
    }

    /**
     * 替换TAB、回车、换行等字符
     * 假如调用链文件数据中包含了以上字符，会导致调用链文件行分隔时出现问题，因此需要替换
     *
     * @param data
     * @return
     */
    public static String replaceSplitChars(String data) {
        if (data == null) {
            return "";
        }
        return data.replace("\t", "")
                .replace("\r", "")
                .replace("\n", "");
    }

    /**
     * 对方法完整调用链文件行进行分隔
     *
     * @param line
     * @param calleeGraph true: 向上的方法完整调用链文件 false: 向下的方法完整调用链文件
     * @return
     */
    public static String[] splitCallGraphLine(String line, boolean calleeGraph) {
        if (StringUtils.isBlank(line)) {
            throw new JavaCG2RuntimeException("传入的行内容为空");
        }

        String[] array = StringUtils.splitPreserveAllTokens(line, JavaCG2Constants.FLAG_TAB);
        if (calleeGraph) {
            if (array.length < JACGConstants.CALL_GRAPH_EE_LINE_MIN_COLUMN_NUM) {
                throw new JavaCG2RuntimeException("向上的方法完整调用链文件分隔后列数太小 " + array.length);
            }
        } else if (array.length < JACGConstants.CALL_GRAPH_ER_LINE_MIN_COLUMN_NUM) {
            throw new JavaCG2RuntimeException("向下的方法完整调用链文件分隔后列数太小 " + array.length);
        }
        return array;
    }

    /**
     * 获取方法级别为0的完整方法及注解
     *
     * @param column1
     * @return
     */
    private static String getFullMethodWithAnnotations4Level0(String column1) {
        return StringUtils.substringAfter(column1, JavaCG2Constants.FLAG_HASHTAG);
    }

    /**
     * 为向上的方法完整调用链解析每行包含的内容
     *
     * @param line
     * @return
     */
    public static CallGraphLineParsed parseCallGraphLine4ee(String line) {
        if (line == null) {
            return null;
        }

        // 对方法完整调用链文件行进行分隔
        String[] lineColumns = splitCallGraphLine(line, true);
        String column1 = lineColumns[0];
        String fullMethodWithAnnotations;
        int nextStartIndex;

        // 获取方法级别
        int methodLevel = getMethodLevel(line);
        if (methodLevel == JACGConstants.CALL_GRAPH_METHOD_LEVEL_START) {
            // 获取方法级别为0的完整方法及注解
            fullMethodWithAnnotations = getFullMethodWithAnnotations4Level0(column1);
            nextStartIndex = 1;
        } else {
            // 方法级别大于0
            // 获取第1个#之后的内容
            int indexHashTag = column1.indexOf(JavaCG2Constants.FLAG_HASHTAG);
            if (indexHashTag == -1) {
                throw new JavaCG2RuntimeException(line + " 未找到字符 " + JavaCG2Constants.FLAG_HASHTAG);
            }
            String column1SubString = column1.substring(indexHashTag + JavaCG2Constants.FLAG_HASHTAG.length());
            // 获取第1个非空格开始的子字符串
            fullMethodWithAnnotations = JACGUtil.getFirstExcludeSubString(column1SubString, JACGConstants.FLAG_CHAR_SPACE);
            nextStartIndex = 2;
        }
        // 为方法完整调用链解析每行包含的内容
        CallGraphLineParsed callGraphLineParsed = parseCallGraphLine(line, methodLevel, fullMethodWithAnnotations, lineColumns, nextStartIndex);
        // 获取调用方法代码行号
        for (String column : lineColumns) {
            if (column.startsWith(JavaCG2Constants.FLAG_LEFT_BRACKET) && column.endsWith(JavaCG2Constants.FLAG_RIGHT_BRACKET)) {
                int indexStart = column.indexOf(JavaCG2Constants.FLAG_COLON);
                String lineNumber = column.substring(indexStart + JavaCG2Constants.FLAG_COLON.length(), column.length() - JavaCG2Constants.FLAG_RIGHT_BRACKET.length());
                callGraphLineParsed.setCallerLineNumber(Integer.valueOf(lineNumber));
                break;
            }
        }
        return callGraphLineParsed;
    }

    /**
     * 为向下的方法完整调用链解析每行包含的内容
     *
     * @param line
     * @return
     */
    public static CallGraphLineParsed parseCallGraphLine4er(String line) {
        if (line == null) {
            return null;
        }

        // 对方法完整调用链文件行进行分隔
        String[] lineColumns = splitCallGraphLine(line, false);
        String fullMethodWithAnnotations;
        int nextStartIndex;

        // 获取方法级别
        int methodLevel = getMethodLevel(line);
        // 包含调用方法代码行号的内容
        String contentContainsLineNumber = null;
        if (methodLevel == JACGConstants.CALL_GRAPH_METHOD_LEVEL_START) {
            // 获取方法级别为0的完整方法及注解
            fullMethodWithAnnotations = getFullMethodWithAnnotations4Level0(lineColumns[0]);
            nextStartIndex = 1;
        } else {
            // 方法级别大于0
            contentContainsLineNumber = lineColumns[0];
            fullMethodWithAnnotations = lineColumns[1];
            nextStartIndex = 2;
        }
        // 为方法完整调用链解析每行包含的内容
        CallGraphLineParsed callGraphLineParsed = parseCallGraphLine(line, methodLevel, fullMethodWithAnnotations, lineColumns, nextStartIndex);
        if (contentContainsLineNumber != null) {
            // 获取调用方法代码行号
            int indexStart = contentContainsLineNumber.indexOf(JavaCG2Constants.FLAG_COLON);
            String lineNumber = contentContainsLineNumber.substring(indexStart + JavaCG2Constants.FLAG_COLON.length(),
                    contentContainsLineNumber.length() - JACGConstants.FLAG_RIGHT_PARENTHESES.length());
            callGraphLineParsed.setCallerLineNumber(Integer.valueOf(lineNumber));
        }
        return callGraphLineParsed;
    }

    /**
     * 获取方法级别
     *
     * @param line
     * @return
     */
    public static int getMethodLevel(String line) {
        String level = StringUtils.substringBetween(line, JACGConstants.FLAG_LEFT_PARENTHESES, JACGConstants.FLAG_RIGHT_PARENTHESES);
        if (!JavaCG2Util.isNumStr(level)) {
            throw new JavaCG2RuntimeException("方法调用行内容非法 " + line);
        }
        return Integer.parseInt(level);
    }

    /**
     * 为方法完整调用链解析每行包含的内容
     *
     * @param line                      行内容
     * @param methodLevel               方法级别
     * @param fullMethodWithAnnotations 完整方法及注解
     * @param lineColumns               行内容分隔后的列
     * @param nextStartIndex            后续内容起始序号
     * @return
     */
    private static CallGraphLineParsed parseCallGraphLine(String line, int methodLevel, String fullMethodWithAnnotations, String[] lineColumns, int nextStartIndex) {
        if (fullMethodWithAnnotations == null) {
            throw new JavaCG2RuntimeException("获取方法与注解信息失败 " + line);
        }

        CallGraphLineParsed callGraphLineParsed = new CallGraphLineParsed();
        callGraphLineParsed.setMethodLevel(methodLevel);

        // 处理完整方法及注解
        handleFullMethodWithAnnotations(callGraphLineParsed, fullMethodWithAnnotations);

        if (lineColumns.length <= nextStartIndex) {
            // 当前行不存在需要继续处理的列
            return callGraphLineParsed;
        }

        // 当前行存在需要继续处理的列
        List<BaseBusinessData> businessDataList = new ArrayList<>();
        for (int i = nextStartIndex; i < lineColumns.length; i++) {
            String column = lineColumns[i];
            if (column.startsWith(JACGConstants.CALL_FLAG_BUSINESS_DATA)) {
                // 方法调用业务功能数据
                String businessDataStr = StringUtils.substringAfter(column, JACGConstants.CALL_FLAG_BUSINESS_DATA);
                // @之前为类型，@之后为值
                String businessDataType = StringUtils.substringBefore(businessDataStr, JACGConstants.FLAG_AT);
                String businessDataValue = StringUtils.substringAfter(businessDataStr, JACGConstants.FLAG_AT);
                // 以下分别为方法调用业务功能数据的类型与值
                BaseBusinessData businessData = new BaseBusinessData(businessDataType, businessDataValue);
                businessDataList.add(businessData);
            } else if (column.startsWith(JACGConstants.CALL_FLAG_CYCLE_START) && column.endsWith(JACGConstants.CALL_FLAG_CYCLE_END)) {
                // 出现循环调用
                String level = StringUtils.substringBetween(column, JACGConstants.FLAG_LEFT_PARENTHESES, JACGConstants.FLAG_RIGHT_PARENTHESES);
                if (level == null) {
                    throw new JavaCG2RuntimeException("方法调用行内容非法 " + line);
                }
                callGraphLineParsed.setCycleCallLevel(Integer.valueOf(level));
            } else if (JACGConstants.CALLEE_FLAG_ENTRY_NO_TAB.equals(column)) {
                // 入口方法
                callGraphLineParsed.setEntryMethodFlag(true);
            } else if (JACGConstants.CALL_FLAG_RUN_IN_OTHER_THREAD_NO_TAB.equals(column)) {
                // 在其他线程中执行
                callGraphLineParsed.setRunInOtherThreadFlag(true);
            } else if (JACGConstants.CALL_FLAG_RUN_IN_SPRING_TX_NO_TAB.equals(column)) {
                // 在事务中执行
                callGraphLineParsed.setRunInTransactionFlag(true);
            } else if (JACGConstants.CALLEE_FLAG_NO_CALLEE_NO_TAB.equals(column)) {
                // 没有没有调用其他方法
                callGraphLineParsed.setNoCallee(true);
            }
        }
        callGraphLineParsed.setBusinessDataList(businessDataList);
        return callGraphLineParsed;
    }

    /**
     * 判断是否包含在其他线程中执行的标志（不对行数据进行完整解析）
     *
     * @param line
     * @return
     */
    public static boolean checkRunInOtherThread(String line) {
        return StringUtils.contains(line, JACGConstants.CALL_FLAG_RUN_IN_OTHER_THREAD);
    }

    /**
     * 判断是否包含在事务中执行的标志（不对行数据进行完整解析）
     *
     * @param line
     * @return
     */
    public static boolean checkRunInTransaction(String line) {
        return StringUtils.contains(line, JACGConstants.CALL_FLAG_RUN_IN_SPRING_TX);
    }

    // 处理完整方法及注解
    private static void handleFullMethodWithAnnotations(CallGraphLineParsed callGraphLineParsed, String fullMethodWithAnnotations) {
        int index = fullMethodWithAnnotations.indexOf(JACGConstants.FLAG_AT);
        String fullMethodWithReturnType;
        if (index == -1) {
            // 方法上不存在注解
            fullMethodWithReturnType = fullMethodWithAnnotations;
        } else {
            // 方法上存在注解
            fullMethodWithReturnType = fullMethodWithAnnotations.substring(0, index);
            String annotations = fullMethodWithAnnotations.substring(index + JACGConstants.FLAG_AT.length());
            String[] annotationArray = StringUtils.splitPreserveAllTokens(annotations, JACGConstants.FLAG_AT);
            callGraphLineParsed.setAnnotations(annotationArray);
        }
        MethodDetail methodDetail = JACGClassMethodUtil.genMethodDetail(fullMethodWithReturnType);
        callGraphLineParsed.setMethodDetail(methodDetail);
    }

    /**
     * 判断指定的方法调用层级是否为第0级
     *
     * @param line
     * @return
     */
    public static boolean isCallGraphLevel0(String line) {
        return StringUtils.startsWith(line, CALL_FLAG_LEVEL_0);
    }

    private JACGCallGraphFileUtil() {
        throw new IllegalStateException("illegal");
    }
}
