CREATE TABLE IF NOT EXISTS jacg_class_reference{appName} (
  record_id int NOT NULL COMMENT '记录id，从1开始',
  class_name varchar(300) NOT NULL COMMENT '引用的完整类名',
  simple_class_name varchar(300) NOT NULL COMMENT '引用的唯一类名',
  referenced_class_name varchar(300) NOT NULL COMMENT '被引用的完整类名',
  referenced_simple_class_name varchar(300) NOT NULL COMMENT '被引用的唯一类名',
  reference_position varchar(100) DEFAULT '' COMMENT '引用位置（多个以,分隔）：supertype=超类/接口，field_type=字段类型，method_signature=方法签名，annotation=注解，method_body=方法体',
  jar_num int NOT NULL COMMENT '类所在的jar文件序号',
  PRIMARY KEY (record_id),
  INDEX idx_cr_scn{appName}(simple_class_name(255)),
  INDEX idx_cr_rscn{appName}(referenced_simple_class_name(255)),
  -- class_name 前缀查询索引（兼容性分析"项目类引用面"统计：项目包前缀 LIKE 匹配，2026-08-29 加）
  INDEX idx_cr_cn{appName}(class_name(255))
) ENGINE=InnoDB DEFAULT CHARSET=utf8 COLLATE=utf8_bin COMMENT='类的引用关系表';
