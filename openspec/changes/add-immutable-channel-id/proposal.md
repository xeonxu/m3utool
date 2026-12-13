# Proposal

## Why

频道目录目前没有独立于名称、URI 和流指纹的持久记录标识；这些字段会变化，因而不能作为稳定的目录主键。新增应用生成且不可手改的 `channel-id`，可让频道记录在元数据、地址或指纹调整后仍保持同一目录身份。

## What Changes

- 为频道数据库中的每条记录新增应用生成的 `channel-id`，使用不依赖频道名称、URI 或指纹的 UUID；现有数据库在首次写回时补齐，新记录在加入数据库时生成。
- 数据库 XLSX 中的 `channel-id` 列应防止普通手工编辑；读取时校验 ID 非空且不重复。已存在的 ID 在合并及其他字段变更时必须保留，不能重新生成。
- `channel-id` 是 XLSX 频道目录的内部键，不写入 M3U 输出。用户说明必须明确告知该值由程序管理，禁止手动修改；工作表保护用于防止误改，不作为防篡改机制。
- 更新用户说明和 OpenSpec 规范。现有指纹优先、标题回退的合并匹配规则保持不变。

## Capabilities

### New Capabilities

无。

### Modified Capabilities

- `channel-catalog`：为目录记录分配、保留并校验不可变的 `channel-id`。
- `spreadsheet-interchange`：在频道数据库 XLSX 中读写和保护 `channel-id` 列，并为无该列的旧数据库补齐 ID。
- `playlist-data`：M3U 输出排除内部 `channel-id`，不改变其他扩展属性的输出行为。

## Impact

影响 `src/m3u-data.lisp` 的记录合并和 M3U 序列化、`src/m3u-xlsx.lisp` 的 XLSX 读写与列保护、使用频道数据库的 CLI 流程、`README.org` 和 `tests/main.lisp`。XLSX 列保护需由工作簿写入路径实现；其保护范围是防止普通误改，不承诺抵御主动解除保护。