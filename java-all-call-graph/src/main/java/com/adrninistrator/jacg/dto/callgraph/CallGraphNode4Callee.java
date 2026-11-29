package com.adrninistrator.jacg.dto.callgraph;

import com.adrninistrator.javacg2.dto.counter.JavaCG2Counter;
import com.adrninistrator.javacg2.util.JavaCG2ClassMethodUtil;

/**
 * @author adrninistrator
 * @date 2021/6/18
 * @description: 生成调用指定类的所有向上的调用关系时，使用的栈中的节点
 */

public class CallGraphNode4Callee {
    // 当前被调用方法HASH+长度
    private final String calleeMethodHash;

    // 当前调用方法HASH+长度
    private String callerMethodHash;

    // 当前被调用方法的完整方法
    private final String calleeFullMethod;

    // 当前被调用方法返回类型
    private final String calleeMethodReturnType;

    // 当前被调用方法的直接或间接的调用方法的数量
    private final JavaCG2Counter callTimes;

    // 调用方边的批量缓存（消除逐行点查的空结果查询，见CallerBatchCache）
    private final CallerBatchCache callerBatchCache = new CallerBatchCache();

    public CallGraphNode4Callee(String calleeMethodHash, String callerMethodHash, String calleeFullMethod, String calleeMethodReturnType) {
        this.calleeMethodHash = calleeMethodHash;
        this.callerMethodHash = callerMethodHash;
        this.calleeFullMethod = calleeFullMethod;
        this.calleeMethodReturnType = calleeMethodReturnType;
        callTimes = new JavaCG2Counter();
    }

    @Override
    public String toString() {
        return JavaCG2ClassMethodUtil.genFullMethodWithReturnType(calleeFullMethod, calleeMethodReturnType);
    }

    // 增加当前被调用方法的直接或间接的调用方法的数量
    public void addCallTimes() {
        callTimes.addAndGet();
    }

    // 获取当前被调用方法的直接或间接的调用方法的数量
    public int getCallTimes() {
        return callTimes.getCount();
    }

    //
    public String getCalleeMethodHash() {
        return calleeMethodHash;
    }

    public String getCallerMethodHash() {
        return callerMethodHash;
    }

    public String getCalleeFullMethod() {
        return calleeFullMethod;
    }

    public String getCalleeMethodReturnType() {
        return calleeMethodReturnType;
    }

    public void setCallerMethodHash(String callerMethodHash) {
        this.callerMethodHash = callerMethodHash;
    }

    public CallerBatchCache getCallerBatchCache() {
        return callerBatchCache;
    }
}
