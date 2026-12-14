# Stream Health Check

## Purpose

记录直播源存活判定与 `check` 命令行为。实现位置：`src/m3u-check.lisp`、`src/m3u-cli.lisp`。

## Requirements

### Requirement: Check HTTP stream responses

对 HTTP(S) URI，系统 MUST 发送 HTTP GET 并在超时内读取响应。启用流数据检查时，5xx 响应 MUST 判为不可用；非 5xx 响应只有在响应头与正文分隔符存在且正文至少 4096 字节时 MUST 判为可用。关闭流数据检查时，判定 MUST 只依赖响应头分隔符是否存在以及状态码是否为 5xx，不依赖正文大小。连接失败或无响应 MUST 判为不可用。

#### Scenario: Stream data meets the threshold

- **WHEN** HTTP(S) 响应不是 5xx，且启用流数据检查后读到至少 4096 字节正文
- **THEN** 检查 MUST 将 URI 判为可用

#### Scenario: Server error or insufficient data

- **WHEN** 响应为 5xx，或启用流数据检查时正文不足 4096 字节
- **THEN** 检查 MUST 将 URI 判为不可用

### Requirement: Treat non-HTTP URIs as alive

对于非 HTTP(S) URI，当前实现 MUST 直接返回可用，不执行网络连通性检查。

#### Scenario: Check an RTP or UDP URI

- **WHEN** 检查目标不是 HTTP(S) URI
- **THEN** 检查 MUST 将其保留为可用项

### Requirement: Filter items concurrently

系统 MUST 使用配置的 worker 数并发检查输入项，并仅返回判定为可用的条目。`check` 命令 MUST 接受输入文件或逗号分隔 URL 列表，二者互斥且必须提供其一；提供输出路径时 MUST 保存可用项，否则 MUST 将可用 URI 输出到标准输出。

#### Scenario: Provide both check input forms

- **WHEN** 同时指定输入文件和 URL 列表，或两者都未指定
- **THEN** `check` MUST 报错并以非零状态退出

#### Scenario: Print alive URIs without an output file

- **WHEN** 检查完成且未指定输出路径
- **THEN** `check` MUST 只将可用项的 URI 输出到标准输出
