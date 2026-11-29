package test.jacg;

import com.adrninistrator.jacg.compatibility.runner.RunnerJarCompatibilityCheckFast;
import com.adrninistrator.jacg.conf.ConfigureWrapper;
import com.adrninistrator.javacg2.conf.JavaCG2ConfigureWrapper;
import com.adrninistrator.javacg2.exceptions.JavaCG2RuntimeException;

/**
 * @author adrninistrator
 * @date 2026/8/8
 * @description: Jar兼容性检查，快速模式（仅检查被使用的类是否存在），检查结果按优先级拆分文件
 * 需要配置 _jacg_jar_compatibility/other_h2_db_path.properties 指定依赖库/JDK的H2数据库（可为空）
 */

public class TestRunnerJarCompatibilityCheckFast {

    public static void main(String[] args) {
        RunnerJarCompatibilityCheckFast runner = new RunnerJarCompatibilityCheckFast(new JavaCG2ConfigureWrapper(false, null),
                new ConfigureWrapper(false, null));
        if (args.length > 0 && "skip".equals(args[0])) {
            // 跳过写入数据库步骤（数据库已写过时使用）
            runner.setSkipWriteDb(true);
        }
        boolean success = runner.run();
        if (!success) {
            throw new JavaCG2RuntimeException("执行失败");
        }
    }
}
