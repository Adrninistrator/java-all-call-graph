package test.jacg;

import com.adrninistrator.jacg.compatibility.runner.RunnerJarCompatibilityCheckTriage;
import com.adrninistrator.jacg.conf.ConfigureWrapper;
import com.adrninistrator.javacg2.exceptions.JavaCG2RuntimeException;

/**
 * @author adrninistrator
 * @date 2026/8/8
 * @description: Jar兼容性检查结果分层聚合（分层统计 + 决策单元 + 链空按包汇总）
 * 可选参数：兼容性检查结果目录路径（_jacg_o_jcc/_时间戳）；不指定时自动探测当前目录下最新的结果目录
 * 输出文件（写入结果目录）：2.结果分层统计与决策单元.md、3.链空记录按包汇总.tsv
 */
public class TestRunnerJarCompatibilityCheckTriage {

    public static void main(String[] args) {
        String jccOutputDirPath = args.length > 0 ? args[0] : null;
        RunnerJarCompatibilityCheckTriage runner = new RunnerJarCompatibilityCheckTriage(new ConfigureWrapper(false, null), jccOutputDirPath);
        if (!runner.run()) {
            throw new JavaCG2RuntimeException("执行失败");
        }
    }
}
