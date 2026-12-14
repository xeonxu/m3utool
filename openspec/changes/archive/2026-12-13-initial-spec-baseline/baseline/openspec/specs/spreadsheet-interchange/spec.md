# Spreadsheet Interchange

## Purpose

记录 XLS/XLSX 与 playlist item 之间的读写和工作表行为。实现位置：`src/m3u-xlsx.lisp`。

## Requirements

### Requirement: Read playlist items from a worksheet

读取器 MUST 读取指定工作表；未指定时 MUST 读取文件的第一个工作表。首行 MUST 作为列标题，`Duration`、`Title`、`URI` MUST 映射到基础字段，其他非空标题 MUST 映射为小写扩展属性。少于三列的记录 MUST 被跳过；空文件或无法读取的文件 MUST 报错。

#### Scenario: Read a named worksheet

- **WHEN** 调用方提供工作表名称
- **THEN** 读取器 MUST 从该工作表读取标题和记录

#### Scenario: Read without a worksheet name

- **WHEN** 调用方未提供工作表名称
- **THEN** 读取器 MUST 使用第一个工作表

### Requirement: Write playlist items to a worksheet

写入器 MUST 先输出固定列 `Duration`、`Title`、`URI`，再为条目中的扩展属性建立动态列。缺失的扩展属性值 MUST 写为空值。未指定工作表名称时，写入器 MUST 使用 `Channel List`。

#### Scenario: Write dynamic attributes

- **WHEN** 条目包含不同的扩展属性
- **THEN** 输出 MUST 包含这些属性对应的列，并为每条记录写入其值或空值

### Requirement: List worksheet names

系统 MUST 提供读取电子表格中工作表名称列表的能力。

#### Scenario: List workbook sheets

- **WHEN** 调用方请求工作表名称
- **THEN** 系统 MUST 返回文件中的工作表名称列表
