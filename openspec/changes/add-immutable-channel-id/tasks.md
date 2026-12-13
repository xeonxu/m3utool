# Tasks

## 1. 批次 0：XLSX 保护技术预检

- [ ] 1.1（建议角色：`scout`）检查 `cl-excel` 生成的 XLSX ZIP/XML 结构，确认其无单元格/工作表保护 API；验证 ZIP 后处理所需依赖和 XML 插入位置，并用 LibreOffice 或 Excel 实测仅 `channel-id` 单元格锁定、其他频道数据单元格可编辑。

## 2. 批次 1：频道 ID 与 M3U 边界

- [ ] 2.1（建议角色：`task`，与 2.2–2.4 共用 `m3u-data.lisp` 负责人）先确认当前 Ironclad 是否提供可用的 UUID API；实现 `channel-id` 生成和格式校验，不得假设未验证的符号存在；用单元测试验证 UUID 格式、非法输入拒绝和重复值校验。
- [ ] 2.2（同一 `m3u-data.lisp` 负责人）更新合并生命周期：命中既有记录时保留目标 ID，新记录缺少有效 ID 时生成 ID，并保持 fingerprint-first/title-fallback 规则不变；用测试验证既有 ID 不被扫描项覆盖、新记录获唯一 ID、元数据变化后 ID 不变。
- [ ] 2.3（同一 `m3u-data.lisp` 负责人）将 XLSX 保留列 `channel-id` 映射为内部保留属性，而不是普通动态属性；用测试验证该列读取、缺列兼容及其他列映射不变。
- [ ] 2.4（同一 `m3u-data.lisp` 负责人）让 M3U 解析丢弃输入中的 `channel-id`，并让 `items-to-m3u`、`save-items-to-m3u` 排除该属性；用解析/序列化测试验证 ID 不可由 M3U 注入或输出，其他扩展属性仍保留。
- [ ] 2.5（建议角色：`task`，独立负责 `m3u-server.lisp`）让 `items-to-m3u-string` 同样排除 `channel-id`；用服务器播放列表输出测试验证 ID 不泄漏且其他属性正常输出。

## 3. 批次 2：XLSX 读写、迁移与保护

- [ ] 3.1（建议由同一 `m3u-xlsx.lisp` 负责人顺序完成 3.1–3.3）实现读取校验：无 `channel-id` 列的旧库可读取并等待首次数据库写回迁移；有列时校验 UUID、非空和工作表内唯一性，错误包含工作表及行号；用 I/O 测试覆盖合法、缺失、无效、重复和旧表路径。
- [ ] 3.2 写入专用 `channel-id` 列，放在既有固定列 `Duration`、`Title`、`URI` 之后；旧数据库首次写回时为旧记录补齐 ID，新记录写入有效且唯一的 ID，写入失败不得静默重建既有 ID；用往返和迁移测试验证列序、值及持久性。
- [ ] 3.3 依据 1.1 的预检结果实现 XLSX ZIP/XML 后处理：保护 `channel-id` 单元格并启用工作表保护，同时保持其他数据单元格可编辑；用 XML 结构测试及 LibreOffice/Excel 手动编辑验证锁定范围。

## 4. 批次 3：数据库流程与用户说明

- [ ] 4.1（建议角色：`task`）验证 `update` 与 `scan --database` 对旧库迁移、匹配既有记录和追加新记录均遵守 ID 生命周期；用临时 XLSX 执行两条流程并检查 ID 唯一、既有 ID 保留及保护状态。
- [ ] 4.2（建议角色：`task`）更新 `README.org`：明确 `channel-id` 由程序生成且禁止手动修改、工作表保护仅用于防误改、M3U 不接受或输出该字段、旧库首次写回会补齐；更正 `update` 对频道匹配规则的过时描述，并核对文档与规范一致。

## 5. 批次 4：集成验收

- [ ] 5.1（建议单一测试集成负责人）运行覆盖 ID 生命周期、XLSX 迁移/保护、`update`、`scan --database`、M3U 文件及服务器输出的相关测试；运行 `openspec validate add-immutable-channel-id --strict`，确认所有行为和规范通过验收。
