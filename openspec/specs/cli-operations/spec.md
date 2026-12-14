# CLI Operations

## Purpose

记录 `m3utool` 当前命令行入口和文件格式分派行为。实现位置：`src/m3u-cli.lisp`。

## Requirements

### Requirement: Expose the current command set

CLI MUST expose `convert`、`update`、`check`、`scan` 和 `server` 五个子命令，并由对应模块处理命令行为。

#### Scenario: Invoke a supported subcommand

- **WHEN** 用户运行上述任一子命令
- **THEN** CLI MUST 将解析后的参数交给该子命令的处理函数

### Requirement: Dispatch playlist and spreadsheet files by extension

通用输入与输出分派 MUST 按文件扩展名识别 `.m3u`、`.m3u8`、`.xls` 和 `.xlsx`，扩展名比较 MUST 忽略大小写。其他扩展名 MUST 报告不支持的格式。

#### Scenario: Load or save a supported file

- **WHEN** 命令通过通用 I/O helper 读取或写入受支持扩展名的路径
- **THEN** `.m3u`/`.m3u8` MUST 使用 M3U 实现，`.xls`/`.xlsx` MUST 使用电子表格实现

### Requirement: Support optional remote Lisp debugging

CLI MUST 支持顶层选项 `--slime-port` 和 `--sly-port`，分别启动 Swank 和 Slynk；两者指定同一端口时 MUST 报错退出。启动的调试服务绑定 `0.0.0.0`。

#### Scenario: Start remote debugging

- **WHEN** 用户指定一个调试端口
- **THEN** CLI MUST 在该端口启动对应调试服务

#### Scenario: Reject colliding debug ports

- **WHEN** 用户为两个调试服务指定相同端口
- **THEN** CLI MUST 报错并以非零状态退出
