# Network Scan

## Purpose

记录针对用户提供的 IPTV 源地址集合生成候选 URI、检查存活状态和保存结果的当前行为。实现位置：`src/m3u-scan.lisp`、`src/m3u-cli.lisp`。

## Requirements

### Requirement: Build candidate URIs from supplied inputs

`scan` MUST 支持检查已有播放列表中的 URI，或根据用户提供的 IP 地址范围与端口定义生成候选 URI。生成模式 MUST 按输入地址与端口组合生成候选项；自定义 URI 模板优先于代理前缀，未指定模板或代理前缀时使用所选协议构造 URI。

#### Scenario: Scan an existing playlist

- **WHEN** 用户为 `scan` 提供 M3U 或 XLS/XLSX 输入文件
- **THEN** 系统 MUST 检查文件中已有条目，而不是生成新的地址组合

#### Scenario: Scan generated candidates

- **WHEN** 用户提供地址范围及端口定义
- **THEN** 系统 MUST 生成候选 URI 并逐项执行存活检查

### Requirement: Save alive scan results

`scan` MUST 仅将可用条目写入指定输出文件；在生成模式下，可选的数据库路径 MUST 接收与现有目录合并后的 XLSX 结果。存活判定 MUST 遵循 `stream-health-check` 规范；可选的元数据指纹处理 MUST 遵循 `stream-fingerprinting` 规范。

#### Scenario: Save filtered results

- **WHEN** 扫描已完成且指定输出文件
- **THEN** 输出文件 MUST 包含存活条目，不包含被判为不可用的条目

#### Scenario: Merge generated scan results

- **WHEN** 生成模式扫描完成且指定数据库路径
- **THEN** 系统 MUST 将存活结果合并到该 XLSX 数据库

## Operational note

该功能会对生成的 URI 发起网络请求。当前实现不验证目标归属；操作人员应仅检查自己管理或明确获准检查的 IPTV 网络和源。
