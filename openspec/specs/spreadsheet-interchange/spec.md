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

写入器 MUST 先输出固定列 `Duration`、`Title`、`URI`，再为条目中的扩展属性建立动态列。缺失的扩展属性值 MUST 写为空值。未指定工作表名称时，写入器 MUST 使用 `Channel List`。当目标工作簿已存在且指定了工作表名称时，写入器 MUST 只更新该工作表，并保留其他工作表的名称及频道记录。目标工作表不存在时，写入器 MUST 新建该工作表且保留现有工作表。

#### Scenario: Write dynamic attributes

- **WHEN** 条目包含不同的扩展属性
- **THEN** 输出 MUST 包含这些属性对应的列，并为每条记录写入其值或空值

#### Scenario: Update a named worksheet without replacing other worksheets

- **WHEN** 调用方将记录写入一个已有多个工作表的 XLSX，并指定其中一个工作表
- **THEN** 指定工作表 MUST 包含本次写入的记录，其他工作表的名称和频道记录 MUST 保持不变

#### Scenario: Add a named worksheet to an existing workbook

- **WHEN** 调用方将记录写入一个不含指定工作表的既有 XLSX
- **THEN** 系统 MUST 新建指定工作表，并保留工作簿中已有工作表的名称和频道记录

### Requirement: Store and protect channel IDs in database workbooks

频道数据库 XLSX MUST 使用专用 `channel-id` 列保存每条记录的 ID。工作表保护 MUST 锁定该列，同时允许编辑其他频道数据；该保护用于防止普通误改，不作为防篡改机制。写入命名工作表后，目标工作表以及其他包含 `channel-id` 列的数据库工作表 MUST 均保持此保护。

#### Scenario: Write a channel database

- **WHEN** 系统写入包含 `channel-id` 的频道数据库工作表
- **THEN** XLSX MUST 输出该列及各记录的 ID，并保护 ID 单元格而不锁定其他频道数据单元格

#### Scenario: Read a valid channel ID column

- **WHEN** 系统读取包含非空、格式有效且不重复 `channel-id` 的数据库工作表
- **THEN** 读取结果 MUST 保留每条记录原有的 ID

#### Scenario: Reject invalid channel IDs

- **WHEN** 工作表包含空值、无效 UUID 或重复的 `channel-id`
- **THEN** 系统 MUST 拒绝将该工作表作为频道数据库载入，并指出 ID 数据无效

#### Scenario: Read a legacy workbook

- **WHEN** 系统读取尚无 `channel-id` 列的旧数据库
- **THEN** 读取 MUST 允许继续，并在数据库首次写回时输出已补齐 ID 且受保护的列

#### Scenario: Protect the selected worksheet

- **WHEN** 系统将包含 `channel-id` 的数据库记录写入一个非首位的命名工作表
- **THEN** ID 单元格 MUST 在该命名工作表中受保护，且保护 MUST NOT 错误地只应用于其他工作表

#### Scenario: Preserve protection on other database worksheets

- **WHEN** 系统写入多工作表数据库中的一个命名工作表，且其他工作表也包含 `channel-id` 列
- **THEN** 所有这些工作表的 ID 单元格 MUST 保持受保护，其他频道数据单元格 MUST 保持可编辑

### Requirement: List worksheet names

系统 MUST 提供读取电子表格中工作表名称列表的能力。

#### Scenario: List workbook sheets

- **WHEN** 调用方请求工作表名称
- **THEN** 系统 MUST 返回文件中的工作表名称列表
