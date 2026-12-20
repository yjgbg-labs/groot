---
name: webhook
description: 创建、修改、查询或排查Groot HTTP Webhook及其GraalJS处理器时使用
---

# Groot Webhook

当用户要求创建、更新、查询、停用、删除或排查 Groot 入站 HTTP Webhook（如接收 Telegram、GitHub、Resend、TradingView 或手机快捷指令回调）时，使用本 skill。涉及公网域名与隧道同步转向 `cloudflare` skill，涉及内网域名解析转向 `dns` skill，涉及周期性后台拉取转向 `schedule` skill。

## 核心约定

- 统一通过 Groot 服务端的 `webhook` 命名空间（`add`、`list`、`get`、`remove`）管理，调用前先按需检索最新工具签名，严禁直接手工编辑运行中的 `kv.jsonl`。
- `webhook` 模块本身保持环境无关，**不直接操作 Cloudflare 或 Mihomo DNS**；公网与内网域名路由由外部对账任务定期读取 `webhook.list` 自动同步（通常在数秒内生效）。
- 处理器脚本运行在隔离的 GraalJS 沙箱中，按内容 `SHA-256` 编译为可缓存函数（`cached = true`），支持顶层异步等待与 `tools.*` SDK，禁止导入 Node/Bun 模块。
- 回复与日志中严禁回显任何 `secretValue` 明文或带密钥的完整回调路径。

## 配置与持久化边界

- **热加载配置（`$GROOT_HOME/application.conf` 的 `webhook` 段）**：
  - `enabled`：是否启动内置 Webhook HTTP 监听，默认 `true`。
  - `host` / `port`：监听地址与端口，默认 `0.0.0.0` 与 `18081`（端口范围 `0`–`65535`）。
  - `defaultCpu` / `defaultTimeout`：未显式指定时处理器默认的 guest CPU 限额（默认 `5s`）与墙钟超时（默认 `30s`）。
  - `maxBodyBytes`：默认入站请求体上限，默认 `1048576` 字节（`1 MiB`）。
- **持久化存储**：定义按 `webhook:def:<name>` 写入共享 `kv.jsonl`（权限 `0600`），服务重启后自动恢复路由表与编译缓存的处理器。

## 关键参数、入站流程与事件结构

- **创建与更新（`webhook.add`，幂等覆盖）**：
  - 上一级参数：`name`（`1`–`128` 字符，仅允许字母数字及 `.`、`_`、`-`）、`enabled`（默认 `true`）、`description`（可选）。
  - 请求体必填：`domains`（非空合法主机名列表，自动转小写去重，不可与其他 webhook 冲突）、`code`（非空 UTF-8 源码，上限 `1 MiB`）。
  - 请求体可选：`path`（默认 `/`；精确或前缀匹配）、`methods`（默认仅 `POST`）、`secretHeader` 与 `secretValue`（须同时设置或同时省略，读取时脱敏为 `hasSecret`）、`maxBodyBytes`、`cpu`、`timeout`、`resource`（逻辑资源声明，受全局 `graaljs.resources` 与并发池统一约束）。
- **入站校验与响应顺序**：
  - 按 `Host` 匹配目标 webhook（未命中返 `404`）→ 检查 `enabled`（禁用返 `503`）→ 检查 HTTP 方法（不符返 `405`）→ 检查 `path`（不符返 `404`）→ 恒定时间比对 `secretHeader`（不符返 `403`）→ 校验请求体大小（超限返 `413`）→ **立即返回 `200 ok`** 并异步提交 GraalJS 任务执行。
- **注入的 `event` 对象**：处理器直接通过唯一形参 `event` 读取 `id`（`whk_` 前缀）、`webhook`、`ts`、`domain`、`method`、`path`、`query`、`headers`（键名已转小写）、`body`（UTF-8 原文）以及当正文为合法 JSON 时自动解析的 `json` 字段。
- **查询与删除**：`webhook.list` 返回不含 `code` 的摘要及实时统计（`inFlight`、`received`、`succeeded`、`failed`、`lastError`、`lastEventAt`）；`webhook.get` 返回含 `code` 的完整详情；`webhook.remove` 删除定义并释放域名占用。

## 错误码与排障建议

- **管理面错误**：`400`（`invalid_webhook` / `invalid_domain`，含 `secretHeader` 与 `secretValue` 未成对提供或资源池校验不通过）、`404`（`webhook_not_found`）、`409`（`domain_conflict`）、`413`（`webhook_limit`，源码超 `1 MiB`）。
- **入站与运行排障**：先通过 `webhook.list` 检查 `received`、`failed` 与 `lastError`；若公网请求一直未到达（`received` 未增长），检查外部对账任务的运行状态与 Cloudflare Tunnel / Mihomo DNS 记录；若需进一步排查脚本内调用链路，查阅用户级 `groot-http.service` 的 journald 结构化日志。
