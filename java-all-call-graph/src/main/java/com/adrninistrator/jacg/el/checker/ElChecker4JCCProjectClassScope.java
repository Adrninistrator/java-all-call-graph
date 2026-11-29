package com.adrninistrator.jacg.el.checker;

import com.adrninistrator.jacg.el.enums.ElConfigEnum;
import com.adrninistrator.jacg.el.manager.ElManager;

/**
 * Jar 兼容性检查项目类范围表达式检查类（2026-11-08）
 *
 * @author adrninistrator
 * @date 2026/11/8
 */
public class ElChecker4JCCProjectClassScope extends JACGElChecker {

    @Override
    protected void jacgDoCheck(ElManager elManager, ElConfigEnum elConfig) {
        elManager.checkProjectClassScope("JIJ", "D:/app/boot.jar", "BOOT-INF/lib/foo.jar",
                "BOOT-INF/classes/a/b/App.class", "a.b.App");
    }
}