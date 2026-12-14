# Proposal

## Why

现有项目规范已直接建立在 `openspec/specs/`，但没有对应的历史基线记录。保存一份带日期的初始快照，便于后续审阅规范演进，而不改变当前运行行为。

## What Changes

- 在本归档变更中保存当前全部项目规范的不可变副本。
- 记录快照日期、范围和校验结果。
- 不修改主规范，不合并任何 requirements；本变更仅用于文档归档。

## Capabilities

### New Capabilities

无。此为文档归档项，`.openspec.yaml` 声明 `skip_specs: true`。

### Modified Capabilities

无。

## Impact

- 归档目录：`openspec/changes/archive/2026-12-13-initial-spec-baseline/`
- 快照范围：归档时 `openspec/specs/` 下的全部规范。
- 代码、CLI、运行时依赖和 API 均不变。
