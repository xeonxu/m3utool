# Spec Delta

## ADDED Requirements

### Requirement: Store and protect channel IDs in database workbooks

频道数据库 XLSX MUST 使用专用 `channel-id` 列保存每条记录的 ID。工作表保护 MUST 锁定该列，同时允许编辑其他频道数据；该保护用于防止普通误改，不作为防篡改机制。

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
