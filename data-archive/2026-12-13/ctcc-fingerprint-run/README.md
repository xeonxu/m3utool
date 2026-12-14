# CTCC 指纹扫描归档

- 归档日期：`2026-12-13`
- 原始输入：`ctcc.m3u`
- 扫描结果：`ctcc-fingerprinted.xlsx`
- 代理：`http://192.168.0.5:7088/udp/`
- 扫描结果：186 条输入，185 条存活并写入结果；其中 185 条均有有效指纹及原始 JSON，重复指纹组为 0。
- 未进入结果：`茶频道HD`。后续尝试获取其指纹仍待完成。
- 实验前说明：本目录是实验开始前的字节级快照，后续实验不得覆盖。

扫描命令：

```sh
qlot exec ros m3utool.ros scan -i ctcc.m3u -o ctcc-fingerprinted.xlsx -P http://192.168.0.5:7088/udp/ -t 3 -w 2 --fingerprint
```

## SHA-256

- `ctcc.m3u`: `e7f472db9df67597bb34aed4930dd6c44a60c02db06ac2ccac7666bbb5d33445`
- `ctcc-fingerprinted.xlsx`: `1169b94f664e5adc5c9356a06adbb98c367a52e5416a0c3e4569213c7f569cdf`
