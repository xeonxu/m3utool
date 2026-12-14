# Design

## Context

参见 `proposal.md - Why`。当前 9 份主规范是已发布的基线；归档项需保留归档时的完整内容，同时避免将已在主规范中的 requirements 再合并一次。

## Goals / Non-Goals

**Goals:**

- 在归档变更内保存 `openspec/specs/` 的同路径快照。
- 通过 OpenSpec 归档命令保留日期化历史记录。

**Non-Goals:**

- 不修改或重写主规范。
- 不改变程序代码、运行时行为或依赖。
- 不将快照内容作为新的 delta specs 合并。

## Decisions

1. **快照使用独立 `baseline/` 目录。** 保存为 `baseline/openspec/specs/<capability>/spec.md`，保留主规范的相对路径与完整 Markdown 内容。此路径不属于变更的 `specs/**/*.md` delta 输出。
2. **设置 `skip_specs: true` 并归档时跳过主规范同步。** 此变更只冻结已存在的文档，不代表行为变化；再次合并会重复添加 requirements。替代方案是创建 delta specs 再合并，但这会混淆历史快照与当前规范。
3. **使用 OpenSpec 日期前缀归档。** 目标为 `openspec/changes/archive/2026-12-13-initial-spec-baseline/`，快照清单记录日期和 9 个源 capability 路径。

## Risks / Trade-offs

- [归档快照不会随主规范后续修改而更新] → 这是版本基线的预期属性；后续基线应创建新的归档记录，而不是覆盖本快照。
- [归档记录与主规范内容重复] → 重复是为了保留时间点快照；主规范仍是当前状态的唯一来源。

## Migration Plan

将当前 9 份主规范原样复制到快照目录，生成包含版本日期及 capability 路径的清单，完成 OpenSpec 校验后归档该变更。无运行时部署或回滚步骤；需要恢复基线时从归档快照读取。
