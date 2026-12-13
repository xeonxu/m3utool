# Spec Delta

## ADDED Requirements

### Requirement: Keep channel IDs internal to the catalog

M3U 输入中的 `channel-id` MUST NOT 被当作频道目录 ID 接受；目录写入流程 MUST 自行分配或保留受信任的 ID。

#### Scenario: Ignore a channel ID supplied by an M3U file
- **WHEN** M3U 条目包含 `channel-id` 扩展属性
- **THEN** 解析结果 MUST 丢弃该属性，且不得用它覆盖频道目录中的 ID

## MODIFIED Requirements

### Requirement: Serialize playlist items as M3U

M3U 输出 MUST 以 `#EXTM3U` 开始，并为每个条目输出一行 `#EXTINF:` 元数据及一行 URI。除内部 `channel-id` 外，条目的属性 MUST 随元数据输出。

#### Scenario: Write a list of items
- **WHEN** 一组 playlist items 被写入 M3U 文件
- **THEN** 输出 MUST 包含列表头以及与输入条目数量对应的元数据/URI 行

#### Scenario: Omit the internal channel ID
- **WHEN** playlist item 包含 `channel-id` 属性并被写入 M3U
- **THEN** 输出 MUST NOT 包含该属性，其他条目属性仍按现有规则输出
