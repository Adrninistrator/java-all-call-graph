package test.jacg;

import com.adrninistrator.jacg.runner.RunnerGenEnvH2Db;
import com.adrninistrator.javacg2.exceptions.JavaCG2RuntimeException;

/**
 * @author adrninistrator
 * @date 2026/8/8
 * @description: 生成基础环境（JDK/Tomcat/依赖库等）的H2数据库文件，供Jar兼容性检查的other_h2_db_path使用
 * 用法：TestGenEnvH2Db {待解析的jar文件或目录路径} {H2数据库文件路径}
 * 示例：TestGenEnvH2Db E:/jdk-21/jmods ./build/jacg_h2db_jdk_21
 * 本类仅为CLI入口壳：参数翻译到 RunnerGenEnvH2Db 构造函数（业务参数不走 String[] args）
 */
public class TestGenEnvH2Db {

    public static void main(String[] args) {
        if (args.length != 2) {
            throw new JavaCG2RuntimeException("需要指定2个参数：{待解析的jar文件或目录路径} {H2数据库文件路径}");
        }
        boolean success = new RunnerGenEnvH2Db(args[0], args[1]).run();
        if (!success) {
            throw new JavaCG2RuntimeException("执行失败");
        }
    }
}
