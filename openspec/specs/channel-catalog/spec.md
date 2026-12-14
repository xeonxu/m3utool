# Channel Catalog

## Purpose

记录频道数据库更新及记录合并规则。实现位置：`src/m3u-data.lisp`、`src/m3u-cli.lisp`。

## Requirements

### Requirement: Match channels during merge

默认合并 MUST 先按双方均存在且相同的 `fingerprint` 匹配；未匹配时 MUST 回退到频道标题匹配。启用 `--by-title` 时 MUST 只按标题匹配。

#### Scenario: Match by fingerprint before title

- **WHEN** 新旧条目具有相同 fingerprint
- **THEN** 合并 MUST 将新条目关联到已有条目，即使标题不同

#### Scenario: Use title-only matching

- **WHEN** 合并启用 `--by-title`
- **THEN** 合并 MUST 仅按标题查找已有条目

### Requirement: Preserve existing primary channels and add alternate URIs

合并 MUST 保留已有条目的顺序及主 URI。新条目匹配到已有频道时，若 URI 与主 URI 或 `uri-2` 至 `uri-20` 中任一 URI 相同，MUST 忽略该重复项；否则 MUST 写入第一个空闲的 `uri-2` 至 `uri-20` 属性。没有空闲备用槽位时，MUST 保持已有条目不变。未匹配的新频道 MUST 按输入顺序追加。

#### Scenario: Add an alternate URI

- **WHEN** 新条目匹配到已有频道且 URI 尚未记录
- **THEN** 合并 MUST 保留原主 URI，并将新 URI 放入首个空闲备用槽位

#### Scenario: Ignore a duplicate URI

- **WHEN** 新条目 URI 已是主 URI 或备用 URI
- **THEN** 合并 MUST NOT 创建重复备用 URI

### Requirement: Update an XLSX database

`update` MUST 从 M3U 或 XLS/XLSX 输入读取新条目，并将合并结果写入目标 XLSX 数据库。目标文件不存在时 MUST 从空数据库开始写入；指定工作表时 MUST 对该工作表读写。

#### Scenario: Create a missing database

- **WHEN** 目标 XLSX 文件不存在
- **THEN** `update` MUST 将输入条目作为初始数据写入目标文件

#### Scenario: Merge into an existing database

- **WHEN** 目标数据库存在
- **THEN** `update` MUST 读取现有条目、应用合并规则并写回数据库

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

## Implementation note

当前默认合并策略是 fingerprint-first、再按标题回退；这与 README 中“以频道名称为主键”的简化描述不完全一致。
