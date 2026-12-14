# Playlist Data

## Purpose

记录播放列表对象、M3U 解析/生成及 URI 转换的当前行为。实现位置：`src/m3u-data.lisp`。

## Requirements

### Requirement: Parse M3U entries into playlist items

解析器 MUST 将每条 `#EXTINF:` 元数据及其后第一个非空、非注释 URI 行组成一个频道条目。没有当前 `#EXTINF:` 项时，普通 URI 行 MUST 被忽略。条目 MUST 保存 duration、title、URI 和扩展属性。

#### Scenario: Parse an entry and its attributes

- **WHEN** 输入包含 `#EXTINF:` 行、扩展属性及后续 URI 行
- **THEN** 解析器 MUST 创建一个条目，并将属性键规范化为小写

#### Scenario: Ignore comments between metadata and URI

- **WHEN** `#EXTINF:` 与 URI 之间出现其他以 `#` 开头的行
- **THEN** 解析器 MUST 跳过这些注释，并将后续首个非空 URI 行关联到当前条目

### Requirement: Keep channel IDs internal to the catalog

M3U 输入中的 `channel-id` MUST NOT 被当作频道目录 ID 接受；目录写入流程 MUST 自行分配或保留受信任的 ID。

#### Scenario: Ignore a channel ID supplied by an M3U file

- **WHEN** M3U 条目包含 `channel-id` 扩展属性
- **THEN** 解析结果 MUST 丢弃该属性，且不得用它覆盖频道目录中的 ID


### Requirement: Serialize playlist items as M3U

M3U 输出 MUST 以 `#EXTM3U` 开始，并为每个条目输出一行 `#EXTINF:` 元数据及一行 URI。除内部 `channel-id` 外，条目的属性 MUST 随元数据输出。

#### Scenario: Write a list of items

- **WHEN** 一组 playlist items 被写入 M3U 文件
- **THEN** 输出 MUST 包含列表头以及与输入条目数量对应的元数据/URI 行

#### Scenario: Omit the internal channel ID

- **WHEN** playlist item 包含 `channel-id` 属性并被写入 M3U
- **THEN** 输出 MUST NOT 包含该属性，其他条目属性仍按现有规则输出

### Requirement: Transform multicast and proxy URIs

当 URI 匹配原始 `udp://`/`rtp://` 地址或 HTTP(S) 代理路径中的 `/udp/`、`/rtp/` 地址时，URI 转换 MUST 能提取 IP 与端口。非空 `server-url` MUST 优先于 `strip-proxy`，并将可识别地址的 IP 与端口追加到新前缀；仅指定 `strip-proxy` 时 MUST 还原为原始传输协议 URI。未匹配 URI MUST 保持原样，除非指定 `server-url`，此时原 URI 会被直接追加到新前缀。

#### Scenario: Replace an existing proxy prefix

- **WHEN** URI 可识别出代理路径中的传输协议、IP 和端口，且提供非空 `server-url`
- **THEN** 转换结果 MUST 使用新前缀和原 IP/端口

#### Scenario: Strip a recognized proxy prefix

- **WHEN** URI 可识别出代理路径中的传输协议、IP 和端口，且仅启用 `strip-proxy`
- **THEN** 转换结果 MUST 使用提取出的传输协议、IP 和端口
