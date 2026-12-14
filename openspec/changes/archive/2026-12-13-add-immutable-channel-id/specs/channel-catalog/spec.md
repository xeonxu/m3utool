# Spec Delta

## ADDED Requirements

### Requirement: Assign persistent channel IDs

每条写入频道数据库的记录 MUST 带有非空 UUID 格式的 `channel-id`，且该 ID 在目标工作表内 MUST 唯一。ID MUST 独立于频道名称、URI 和指纹生成，并在记录的其他字段变化时保持不变。

#### Scenario: Initialize a new database
- **WHEN** M3U 或 XLSX 条目首次写入新的频道数据库
- **THEN** 每条记录 MUST 获得唯一的 `channel-id`

#### Scenario: Migrate a legacy database
- **WHEN** 更新一个尚无 `channel-id` 列的现有频道数据库
- **THEN** 写回 MUST 为所有既有记录分配唯一的 `channel-id`，并持久保存这些值

#### Scenario: Merge a scan result into an existing channel
- **WHEN** 扫描结果按现有合并规则匹配到数据库中的记录
- **THEN** 合并 MUST 保留数据库记录原有的 `channel-id`，不得被扫描条目覆盖

#### Scenario: Change channel metadata
- **WHEN** 频道记录的名称、台标、URI 或指纹发生变化并写回数据库
- **THEN** 该记录 MUST 保留原有的 `channel-id`
