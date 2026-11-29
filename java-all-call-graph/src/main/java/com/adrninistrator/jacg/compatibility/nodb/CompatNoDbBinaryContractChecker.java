package com.adrninistrator.jacg.compatibility.nodb;

import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Deque;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * 无主库二进制契约检查（2026-11-16）
 * <p>
 * 只检查“项目类与当前包内类型”的结构性不兼容，避免像已删除的“升级继承关系变化”那样输出全量继承差异：
 * - 项目具体类未实现接口/抽象类的抽象方法（运行时 AbstractMethodError）；
 * - 项目类继承/实现了已变为 final 的类型（VerifyError / IncompatibleClassChangeError）；
 * - 直接父类/接口的 class/interface 类型发生变化（IncompatibleClassChangeError）。
 * <p>
 * 反射、动态代理、运行时注册不在静态可判定范围。
 *
 * @author adrninistrator
 * @date 2026/11/16
 */
public class CompatNoDbBinaryContractChecker {

    private static final int ACC_STATIC = 0x0008;
    private static final int ACC_FINAL = 0x0010;
    private static final int ACC_INTERFACE = 0x0200;
    private static final int ACC_ABSTRACT = 0x0400;

    private final CompatNoDbIndex index;

    public CompatNoDbBinaryContractChecker(CompatNoDbIndex index) {
        this.index = index;
    }

    /**
     * @return 契约不兼容记录（已去重、按项目类/问题排序）
     */
    public List<Finding> check() {
        Map<String, Integer> classAccessMap = index.getClassAccessFlagsMap();
        Map<String, List<String>> upwardMap = index.getUpwardMap();
        Map<String, Map<String, String>> upwardTypeMap = index.getUpwardTypeMap();
        Map<String, Integer> methodAccessMap = index.getMethodAccessFlagsMap();

        // 唯一类名 -> 方法键（methodName(args)|returnType）
        Map<String, Set<String>> methodsByClass = new HashMap<>(1 << 16);
        for (String methodDefKey : index.getMethodDefKeys()) {
            int colonIndex = methodDefKey.indexOf(':');
            if (colonIndex <= 0) {
                continue;
            }
            methodsByClass.computeIfAbsent(methodDefKey.substring(0, colonIndex), k -> new HashSet<>())
                    .add(methodDefKey.substring(colonIndex + 1));
        }

        Map<String, Set<String>> closureCache = new HashMap<>(1 << 12);
        Set<String> findingKeys = new LinkedHashSet<>();
        List<Finding> findingList = new ArrayList<>();
        for (String projectClass : index.getProjectClasses()) {
            Integer projectAccess = classAccessMap.get(projectClass);
            if (projectAccess == null) {
                continue;
            }
            boolean projectConcrete = (projectAccess & (ACC_INTERFACE | ACC_ABSTRACT)) == 0;
            Set<String> closure = closure(projectClass, upwardMap, closureCache);

            for (String upwardClass : closure) {
                Integer upwardAccess = classAccessMap.get(upwardClass);
                if (upwardAccess == null) {
                    continue;
                }
                // 1. 继承/实现了 final 类型
                if ((upwardAccess & ACC_FINAL) != 0) {
                    addFinding(findingList, findingKeys, projectClass, upwardClass,
                            "继承/实现了 final 类型", "当前包中该类型为 final；项目类在旧版本编译，运行时可能 VerifyError/IncompatibleClassChangeError");
                }
                if (!projectConcrete) {
                    continue;
                }
                // 2. 具体项目类未实现接口/抽象类的抽象方法
                if ((upwardAccess & (ACC_INTERFACE | ACC_ABSTRACT)) == 0) {
                    continue;
                }
                Set<String> methodPartSet = methodsByClass.get(upwardClass);
                if (methodPartSet == null) {
                    continue;
                }
                for (String methodPart : methodPartSet) {
                    if (methodPart.indexOf('|') < 0) {
                        continue;
                    }
                    Integer methodAccess = methodAccessMap.get(upwardClass + ":" + methodPart);
                    if (methodAccess == null || (methodAccess & ACC_ABSTRACT) == 0
                            || (methodAccess & ACC_STATIC) != 0 || methodPart.startsWith("<")) {
                        continue;
                    }
                    if (!hasConcreteMethod(projectClass, methodPart, closure, methodsByClass, methodAccessMap)) {
                        addFinding(findingList, findingKeys, projectClass, upwardClass,
                                "未实现抽象方法", methodPart + "（运行时可能 AbstractMethodError）");
                    }
                }
            }

            // 3. class/interface 类型变化（仅看直接继承/实现边）
            Map<String, String> directTypeMap = upwardTypeMap.get(projectClass);
            if (directTypeMap == null) {
                continue;
            }
            for (Map.Entry<String, String> entry : directTypeMap.entrySet()) {
                Integer upwardAccess = classAccessMap.get(entry.getKey());
                if (upwardAccess == null) {
                    continue;
                }
                if ("e".equals(entry.getValue()) && (upwardAccess & ACC_INTERFACE) != 0) {
                    addFinding(findingList, findingKeys, projectClass, entry.getKey(),
                            "父类类型变化", "项目类原 extends 的类当前为 interface（IncompatibleClassChangeError）");
                } else if ("i".equals(entry.getValue()) && (upwardAccess & ACC_INTERFACE) == 0) {
                    addFinding(findingList, findingKeys, projectClass, entry.getKey(),
                            "接口类型变化", "项目类原 implements 的接口当前为 class/abstract class（IncompatibleClassChangeError）");
                }
            }
        }
        findingList.sort((o1, o2) -> {
            int projectCompare = o1.projectClass.compareTo(o2.projectClass);
            return projectCompare != 0 ? projectCompare : o1.issue.compareTo(o2.issue);
        });
        return findingList;
    }

    private Set<String> closure(String className, Map<String, List<String>> upwardMap,
                                Map<String, Set<String>> closureCache) {
        Set<String> cached = closureCache.get(className);
        if (cached != null) {
            return cached;
        }
        Set<String> result = new LinkedHashSet<>();
        Deque<String> queue = new ArrayDeque<>();
        queue.add(className);
        while (!queue.isEmpty()) {
            String current = queue.poll();
            List<String> upwardList = upwardMap.get(current);
            if (upwardList == null) {
                continue;
            }
            for (String upward : upwardList) {
                if (result.add(upward)) {
                    queue.add(upward);
                }
            }
        }
        closureCache.put(className, result);
        return result;
    }

    private boolean hasConcreteMethod(String projectClass, String methodPart, Set<String> closure,
                                      Map<String, Set<String>> methodsByClass,
                                      Map<String, Integer> methodAccessMap) {
        int pipeIndex = methodPart.indexOf('|');
        if (pipeIndex < 0) {
            return false;
        }
        String methodNameAndArgs = methodPart.substring(0, pipeIndex);
        Set<String> searchClasses = new LinkedHashSet<>();
        searchClasses.add(projectClass);
        searchClasses.addAll(closure);
        for (String className : searchClasses) {
            Set<String> methodPartSet = methodsByClass.get(className);
            if (methodPartSet == null) {
                continue;
            }
            for (String candidate : methodPartSet) {
                if (!candidate.startsWith(methodNameAndArgs + "|")) {
                    continue;
                }
                Integer access = methodAccessMap.get(className + ":" + candidate);
                if (access != null && (access & ACC_ABSTRACT) == 0 && (access & ACC_STATIC) == 0) {
                    return true;
                }
            }
        }
        return false;
    }

    private void addFinding(List<Finding> findingList, Set<String> findingKeys, String projectClass,
                            String relatedClass, String issue, String evidence) {
        String key = projectClass + "|" + relatedClass + "|" + issue + "|" + evidence;
        if (!findingKeys.add(key)) {
            return;
        }
        findingList.add(new Finding(fullName(projectClass), fullName(relatedClass), issue, evidence));
    }

    private String fullName(String uniqueClassName) {
        String fullClassName = index.getFullClassNameByUnique(uniqueClassName);
        return fullClassName == null ? uniqueClassName : fullClassName;
    }

    public static class Finding {
        private final String projectClass;
        private final String relatedClass;
        private final String issue;
        private final String evidence;

        public Finding(String projectClass, String relatedClass, String issue, String evidence) {
            this.projectClass = projectClass;
            this.relatedClass = relatedClass;
            this.issue = issue;
            this.evidence = evidence;
        }

        public String getProjectClass() {
            return projectClass;
        }

        public String getRelatedClass() {
            return relatedClass;
        }

        public String getIssue() {
            return issue;
        }

        public String getEvidence() {
            return evidence;
        }
    }
}