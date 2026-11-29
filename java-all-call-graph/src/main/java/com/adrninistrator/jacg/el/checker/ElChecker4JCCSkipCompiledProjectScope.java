package com.adrninistrator.jacg.el.checker;

import com.adrninistrator.jacg.el.enums.ElConfigEnum;
import com.adrninistrator.jacg.el.manager.ElManager;

/**
 * Jar 兼容性检查“本次会重新编译的项目类”范围表达式检查类（2026-11-24）
 *
 * @author adrninistrator
 * @date 2026/11/24
 */
public class ElChecker4JCCSkipCompiledProjectScope extends JACGElChecker {

    @Override
    protected void jacgDoCheck(ElManager elManager, ElConfigEnum elConfig) {
        elManager.checkSkipCompiledProjectScope("JIJ", "D:/app/boot.jar", "BOOT-INF/lib/foo.jar",
                "BOOT-INF/classes/a/b/App.class", "a.b.App");
    }
}