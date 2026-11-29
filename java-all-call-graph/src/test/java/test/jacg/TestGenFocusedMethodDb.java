package test.jacg;

import com.adrninistrator.jacg.compatibility.runner.RunnerGenFocusedMethodDb;
import com.adrninistrator.jacg.conf.ConfigureWrapper;
import com.adrninistrator.javacg2.exceptions.JavaCG2RuntimeException;

/**
 * @author adrninistrator
 * @date 2026/8/28
 * @description: 生成focused方法级小库（兼容性分析的方法级深挖），独立入口（供AI直调/后续MCP包装）
 * 单单元模式：TestGenFocusedMethodDb {结果目录路径} {决策单元key，格式 优先级|顶层入口类|缺失根包} [fullUnit]
 * 合并模式：  TestGenFocusedMethodDb {结果目录路径} -merge {决策单元key1} {决策单元key2} ...
 *            （多个单元一次执行，jar全局去重只解析一次；决策单元key从 2.决策单元_带预取证.md 的列拼出）
 * 本类仅为CLI入口壳：参数翻译到 RunnerGenFocusedMethodDb 构造函数/setter（业务参数不走 String[] args）
 */
public class TestGenFocusedMethodDb {

    public static void main(String[] args) {
        if (args.length < 2) {
            throw new JavaCG2RuntimeException("需要至少2个参数：{结果目录路径} {决策单元key}（单单元）；或 {结果目录路径} -merge {key1} {key2}...（合并模式）");
        }
        if ("-merge".equals(args[1])) {
            if (args.length < 3) {
                throw new JavaCG2RuntimeException("合并模式需要至少1个决策单元key");
            }
            RunnerGenFocusedMethodDb runner = new RunnerGenFocusedMethodDb(new ConfigureWrapper(false, null), args[0], null);
            runner.setUnitKeyList(java.util.Arrays.asList(args).subList(2, args.length));
            if (!runner.run()) {
                throw new JavaCG2RuntimeException("执行失败");
            }
            return;
        }
        RunnerGenFocusedMethodDb runner = new RunnerGenFocusedMethodDb(new ConfigureWrapper(false, null), args[0], args[1]);
        if (args.length >= 3 && Boolean.parseBoolean(args[2])) {
            runner.setFullUnit(true);
        }
        if (!runner.run()) {
            throw new JavaCG2RuntimeException("执行失败");
        }
    }
}
