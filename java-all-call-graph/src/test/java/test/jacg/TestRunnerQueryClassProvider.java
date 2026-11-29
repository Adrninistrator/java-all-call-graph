package test.jacg;

import com.adrninistrator.jacg.compatibility.runner.RunnerQueryClassProvider;
import com.adrninistrator.jacg.conf.ConfigureWrapper;
import com.adrninistrator.javacg2.exceptions.JavaCG2RuntimeException;

import java.util.Arrays;
import java.util.List;

/**
 * @author adrninistrator
 * @date 2026/8/8
 * @description: 类提供方反查（指定类在主库与全部环境库中由哪个jar提供）
 * 参数：一个或多个完整类名，如 jakarta.annotation.PostConstruct javax.annotation.PostConstruct
 * 依赖配置：_jacg_config/config_db.properties（主库）、_jacg_jar_compatibility/other_h2_db_path.properties（环境库）
 */
public class TestRunnerQueryClassProvider {

    public static void main(String[] args) {
        if (args.length == 0) {
            System.err.println("用法: test.jacg.TestRunnerQueryClassProvider <完整类名1> [完整类名2 ...]");
            System.exit(1);
        }
        List<String> classNames = Arrays.asList(args);
        RunnerQueryClassProvider runner = new RunnerQueryClassProvider(new ConfigureWrapper(false, null), classNames);
        if (!runner.run()) {
            throw new JavaCG2RuntimeException("执行失败");
        }
    }
}
