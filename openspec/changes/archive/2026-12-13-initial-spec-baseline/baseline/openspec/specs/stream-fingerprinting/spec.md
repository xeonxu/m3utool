# Stream Fingerprinting

## Purpose

记录基于 `ffprobe` 的流信息提取、指纹计算和条目补充行为。实现位置：`src/m3u-fingerprint.lisp`。

## Requirements

### Requirement: Extract stream metadata

启用指纹处理时，系统 MUST 调用 `ffprobe` 获取流 JSON，并从中提取可用的 DVB 节目字段以及视频、音频字段。元数据不可用或处理失败时，系统 MUST 保留错误信息，不得伪造字段值。

#### Scenario: Extract available program and stream fields

- **WHEN** `ffprobe` 返回可解析的节目或音视频流数据
- **THEN** 系统 MUST 将可用字段补充到条目的扩展属性

### Requirement: Store a stable fingerprint and raw metadata

系统 MUST 对 `ffprobe` 原始 JSON 计算 SHA-256 十六进制摘要，保存为 `fingerprint`，并将原始 JSON 保存为 `fingerprint-raw`。可用的结构化属性包括 service/program、video 与 audio 元数据；处理失败时 MUST 保存 `fingerprint-error`。

#### Scenario: Fingerprint a stream

- **WHEN** `ffprobe` 返回非空 JSON
- **THEN** 条目 MUST 包含该 JSON 的 SHA-256 十六进制摘要和原始 JSON

#### Scenario: Skip an existing fingerprint

- **WHEN** 调用方启用 `skip-if-exists` 且条目已有 fingerprint
- **THEN** 系统 MUST 跳过该条目的重新探测

### Requirement: Probe proxied multicast URIs

提供代理前缀时，系统 MUST 仅将非 HTTP(S) URI 转换为代理 URI 供 `ffprobe` 使用；条目的原始 URI MUST 保持不变。

#### Scenario: Probe a non-HTTP URI through a proxy

- **WHEN** 条目 URI 不是 HTTP(S)，且指定了代理前缀
- **THEN** `ffprobe` MUST 使用转换后的代理 URI

## Implementation note

代码实际将 `fingerprint` 写为 SHA-256 十六进制摘要；源码注释中“base64-encoded”与实现不符。
