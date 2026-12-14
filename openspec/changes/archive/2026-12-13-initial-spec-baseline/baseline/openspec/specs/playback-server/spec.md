# Playback Server

## Purpose

记录从 XLSX 频道数据库提供 Web 播放器、动态 M3U 和单频道启动文件的行为。实现位置：`src/m3u-server.lisp`、`src/m3u-cli.lisp`。

## Requirements

### Requirement: Serve the player and playlist endpoints

服务 MUST 从指定 XLSX 数据库加载频道条目，并提供 `/` Web 播放器和 `/playlist.m3u` 动态播放列表。请求中的 `sheet` 参数 MUST 覆盖启动时配置的工作表；若未指定，则使用启动配置或 XLSX 默认工作表。为列表 URI 应用配置的代理重写选项后，服务 MUST 返回 M3U 内容。

#### Scenario: Request a playlist for a selected sheet

- **WHEN** 请求 `/playlist.m3u` 并提供 `sheet` 查询参数
- **THEN** 服务 MUST 从该工作表读取条目并返回 M3U 播放列表

#### Scenario: Open the web player

- **WHEN** 客户端请求根路径 `/`
- **THEN** 服务 MUST 返回频道列表和播放器页面

### Requirement: Provide a single-channel launch playlist

服务 MUST 提供 `/launch.m3u`，接收 `url` 和可选 `title` 查询参数，并返回包含单个频道的 M3U 下载响应。

#### Scenario: Launch one channel in an external player

- **WHEN** 客户端请求 `/launch.m3u` 并提供频道 URL
- **THEN** 响应 MUST 包含该频道的 M3U 条目，并标记为附件下载

### Requirement: Start HTTP and HTTPS acceptors from configuration

`server` MUST 支持配置绑定地址、HTTP 端口和 HTTPS 端口；默认绑定地址为 `0.0.0.0`。HTTPS MUST 仅在当前工作目录同时存在 `cert.pem` 与 `key.pem` 时启动。若没有任何 acceptor 成功启动，进程 MUST 以非零状态退出。

#### Scenario: Start HTTPS without certificates

- **WHEN** 指定 HTTPS 端口但当前工作目录缺少证书或私钥
- **THEN** HTTPS acceptor MUST NOT 启动

#### Scenario: Start with no active listener

- **WHEN** 配置未能启动任何 HTTP 或 HTTPS acceptor
- **THEN** 服务 MUST 报错并以非零状态退出
