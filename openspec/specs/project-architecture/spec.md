# Project Architecture

## Purpose

记录 `m3utool` 的 ASDF 系统装配、启动入口、模块边界及依赖关系。依据 `m3utool.asd`、`m3utool.ros` 与 `src/` 中当前实现整理；这是架构基线，不代表功能变更提案。

## Current Architecture

### Application dependency graph

箭头表示“调用方依赖被调用方”。

```mermaid
flowchart TD
  ros["m3utool.ros"] --> asdf["ASDF system: m3utool"]
  asdf --> cli["m3u-cli"]
  asdf -. "build hook" .-> deploy["deploy-settings"]
  cli --> version["m3u-version"]
  cli --> data["m3u-data"]
  cli --> xlsx["m3u-xlsx"]
  cli --> check["m3u-check"]
  cli --> fingerprint["m3u-fingerprint"]
  cli --> scan["m3u-scan"]
  cli --> server["m3u-server"]
  xlsx --> data
  check --> data
  fingerprint --> data
  fingerprint --> xlsx
  scan --> data
  scan --> check
  scan --> fingerprint
  scan --> xlsx
  server --> data
  server --> xlsx
```

### Module responsibilities

| ASDF component / package | Source | 当前职责 |
|---|---|---|
| `version` / `m3u-version` | `src/version.lisp` | 读取版本号，缺失时回退为 `latest` |
| `deploy-settings` | `src/deploy-settings.lisp` | 配置 Deploy 构建 hook |
| `m3u-data` | `src/m3u-data.lisp` | 共享频道模型、M3U 处理、URI 转换、条目合并 |
| `m3u-xlsx` | `src/m3u-xlsx.lisp` | 频道条目与电子表格之间的读写 |
| `m3u-check` | `src/m3u-check.lisp` | URI 存活检查与并发过滤 |
| `m3u-fingerprint` | `src/m3u-fingerprint.lisp` | 调用 `ffprobe` 提取流元数据并计算指纹 |
| `m3u-scan` | `src/m3u-scan.lisp` | 生成扫描候选 URI、编排检查和结果保存/合并 |
| `m3u-server` | `src/m3u-server.lisp` | 提供 Web 播放器、M3U 与单频道启动响应 |
| `m3u-cli` | `src/m3u-cli.lisp` | 命令解析与应用层编排；导出 `main` |

### ASDF dependency boundary

`m3utool.asd` 的应用组件按以下顺序装配：`version` → `deploy-settings` → `m3u-data` → `m3u-xlsx` → `m3u-check` → `m3u-fingerprint` → `m3u-scan` → `m3u-server` → `m3u-cli`。共享模型位于 `m3u-data`；I/O、检查、指纹和服务模块消费该模型，`m3u-scan` 组合扫描相关模块，`m3u-cli` 负责调用各应用模块。

ASDF 系统在 `:depends-on` 中声明直接运行时依赖：`clingon`、`cl-ppcre`、`cl-excel`、`alexandria`、`str`、`dexador`、`lparallel`、`bordeaux-threads`、`hunchentoot`、`swank`、`slynk`、`cl-json`、`ironclad`。Deploy 通过 `:defsystem-depends-on` 声明。测试系统 `m3utool/tests` 依赖 `m3utool` 和 `rove`。

### Startup and build

`m3utool.asd` 将部署操作配置为 `deploy-console-op`，构建名为 `m3utool` 的程序，并将 `m3u-cli:main` 设为 entry point。`m3utool.ros` 初始化 ASDF，若当前目录存在 `.qlot/setup.lisp` 则加载 Qlot 环境，加载 `m3utool` 后将参数传给 `m3u-cli:main`。`deploy-settings` 是构建期 hook，不是 CLI 运行时业务模块。

## Requirements

### Requirement: Use one shared playlist-item model

应用模块 MUST 通过 `m3u-data:playlist-item` 及其字段/属性表示频道条目。`m3u-data` MUST 保持为不依赖 XLSX、检查、指纹、扫描、服务或 CLI 模块的共享核心；消费条目数据的适配模块 MUST 依赖该核心，而不得维护互不兼容的平行频道模型。

#### Scenario: Pass channel data between modules

- **WHEN** CLI 将条目交给电子表格、检查、指纹、扫描或服务逻辑
- **THEN** 各模块 MUST 使用共享的 playlist-item 数据表示

### Requirement: Assemble callers after their module dependencies

ASDF MUST 在加载 `m3utool` 时先加载被依赖模块，再加载其调用方。当前组件顺序 MUST 保持为 `version`、`deploy-settings`、`m3u-data`、`m3u-xlsx`、`m3u-check`、`m3u-fingerprint`、`m3u-scan`、`m3u-server`、`m3u-cli`，除非依赖关系同步调整。

#### Scenario: Load the application system

- **WHEN** ASDF 加载 `m3utool`
- **THEN** 系统 MUST 按已声明的组件顺序加载，并以 `m3u-cli:main` 作为部署入口

### Requirement: Separate runtime, build-time, and test dependencies

ASDF MUST 将应用运行时依赖声明在 `m3utool` 系统，将 Deploy 声明为系统构建依赖，并将 `rove` 限定在 `m3utool/tests` 测试系统。Roswell 启动脚本 MUST 将应用参数转交给 `m3u-cli:main`。

#### Scenario: Run the Roswell launcher

- **WHEN** 用户通过 `m3utool.ros` 启动程序
- **THEN** 启动脚本 MUST 加载应用系统并将命令行参数传递给 CLI 入口

## Implementation note

`m3u-check.lisp` 源码引用 `usocket` 与 `babel`，但它们不在 `m3utool.asd` 顶层 `:depends-on` 列表中；本基线记录该源码依赖事实，不对其是否由其他系统间接提供作额外假设。
