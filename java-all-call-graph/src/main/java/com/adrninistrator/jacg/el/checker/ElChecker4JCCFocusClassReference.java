package com.adrninistrator.jacg.el.checker;

import com.adrninistrator.jacg.el.enums.ElConfigEnum;
import com.adrninistrator.jacg.el.manager.ElManager;
import com.adrninistrator.javacg2.el.checker.JavaCG2ElChecker4ParseClass;

/**
 * @author adrninistrator
 * @date 2026/8/8
 * @description: Jar兼容性检查关注范围表达式的检查类
 */
public class ElChecker4JCCFocusClassReference extends JACGElChecker {

    @Override
    protected void jacgDoCheck(ElManager elManager, ElConfigEnum elConfig) {
        elManager.checkFocusJCCClassReference(JavaCG2ElChecker4ParseClass.CLASS_NAME_EXAMPLE,
                JavaCG2ElChecker4ParseClass.CLASS_NAME_EXAMPLE);
    }
}
