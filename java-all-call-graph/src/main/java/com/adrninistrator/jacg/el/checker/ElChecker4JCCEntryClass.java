package com.adrninistrator.jacg.el.checker;

import com.adrninistrator.jacg.el.enums.ElConfigEnum;
import com.adrninistrator.jacg.el.manager.ElManager;
import com.adrninistrator.javacg2.el.checker.JavaCG2ElChecker4ParseClass;

/**
 * @author adrninistrator
 * @date 2026/10/7
 * @description: Jar兼容性检查向上调用链入口类表达式检查类
 */
public class ElChecker4JCCEntryClass extends JACGElChecker {

    @Override
    protected void jacgDoCheck(ElManager elManager, ElConfigEnum elConfig) {
        elManager.checkEntryJCCClassMatch(JavaCG2ElChecker4ParseClass.CLASS_NAME_EXAMPLE);
    }
}
