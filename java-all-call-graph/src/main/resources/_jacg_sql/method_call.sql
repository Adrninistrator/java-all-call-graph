CREATE TABLE IF NOT EXISTS jacg_method_call{appName} (
  call_id int NOT NULL COMMENT '方法调用序号，从1开始',
  enabled tinyint NOT NULL COMMENT '是否启用，1:启用，0:未启用',
  call_type varchar(50) NOT NULL COMMENT '调用类型，参考 JavaCG2CallTypeEnum 枚举类',
  caller_method_hash varchar(32) NOT NULL COMMENT '调用方，方法hash+字节数',
  caller_simple_class_name varchar(300) NOT NULL COMMENT '调用方，唯一类名（完整类名或简单类名）',
  caller_method_name varchar(300) NOT NULL COMMENT '调用方，方法名',
  caller_full_method text NOT NULL COMMENT '调用方，完整方法（类名+方法名+参数）',
  caller_line_number int NOT NULL COMMENT '调用方法源代码行号',
  caller_return_type varchar(255) NOT NULL COMMENT '调用方法的返回类型',
  callee_method_hash varchar(32) NOT NULL COMMENT '被调用方，方法hash+字节数',
  callee_simple_class_name varchar(300) NOT NULL COMMENT '被调用方，唯一类名（完整类名或简单类名），需要有单列索引',
  callee_method_name varchar(300) NOT NULL COMMENT '被调用方，方法名',
  callee_full_method text NOT NULL COMMENT '被调用方，完整方法（类名+方法名+参数）',
  callee_array_dimensions tinyint NOT NULL COMMENT '被调用方，对象数组的维度，为0代表不是数组类型',
  callee_obj_type varchar(10) NOT NULL COMMENT '被调用对象类型，t:调用当前实例的方法，sf:调用静态字段的方法，f:调用字段的方法，v:调用其他变量的方法',
  raw_return_type varchar(255) NOT NULL COMMENT '被调用方法原始的返回类型',
  actual_return_type varchar(255) NOT NULL COMMENT '被调用方法实际的返回类型',
  call_flags int NOT NULL COMMENT '方法调用标志',
  caller_jar_num int DEFAULT NULL COMMENT '调用方法jar文件序号',
  callee_jar_num int DEFAULT NULL COMMENT '被调用方法jar文件序号',
  description varchar(255) NOT NULL COMMENT '描述信息，默认为空',
  PRIMARY KEY (call_id),
  INDEX idx_mc_rmh{appName}(caller_method_hash),
  -- idx_mc_hash 含 call_type 列：兼容性检查被调方驱动扫描的门禁查询（被调用方法hash+调用类型统计）为索引覆盖查询，不回表
  INDEX idx_mc_hash{appName}(callee_method_hash, caller_method_hash, call_type),
  INDEX idx_mc_rscn{appName}(caller_simple_class_name(255)),
  -- 需要使用的单列索引
  INDEX idx_mc_escn{appName}(callee_simple_class_name(255)),
  -- call_type 单列索引，用于占位方法调用处理
  INDEX idx_mc_call_type{appName}(call_type)
) ENGINE=InnoDB DEFAULT CHARSET=utf8 COLLATE=utf8_bin COMMENT='方法调用关系表';