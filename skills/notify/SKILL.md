---
name: notify
description: 设置条件或定时会话唤醒通知及排查投递问题时使用
---

# 会话通知与条件唤醒

当需要在后台异步等待外部条件满足（如 CI 构建完成、PR 检查收敛、外部消息到达）或在指定时刻唤醒并通知当前 OpenCode / Antigravity 会话，无需在当前回合轮询阻塞时，使用本 skill。不绑定特定对话的常驻周期任务归属 `schedule` skill。

## 核心约定与投递机制

- 统一通过 Groot 服务端的 `notify` 命名空间（`when`、`at`、`list`、`cancel`，以及仅终端暴露的调试入口 `send`）执行，调用前先按需检索最新工具签名。
- **隐式会话上下文绑定**：在 Code Mode 与绑定会话的 GraalJS 上下文中，`sessionId` 与 `cwd` 由宿主运行时自动注入并从工具入参签名中隐藏，调用方无需也不能手工伪造；触发器内的判定脚本会自动继承注册时的 `sessionId` 与 `cwd`。
- **服务端直投路由**：
  - OpenCode 会话（`ses` 前缀标识）：服务端读取本机 OpenCode 服务状态文件并校验进程存活，直接向目标会话投递带幂等标识的合成唤醒消息。
  - Antigravity 会话（UUID 标识）：服务端扫描存活的 `language_server` 守护进程（按最新修改时间排序，支持多实例故障转移）并通过 Connect-RPC 直接唤醒目标对话。

## 关键参数、默认值与配置边界

- **热加载配置（`$GROOT_HOME/application.conf` 的 `notifications` 段）**：
  - `maxActiveTriggers`：活动触发器总数上限，默认 `256`。
  - `defaultEvery` / `defaultCpu` / `defaultScriptTimeout`：默认探测间隔 `15s`、单次判定 guest CPU 限额 `2s`、单次判定墙钟超时 `30s`。
  - `deliveryTimeout` / `deliveryRetry`：单次直投超时默认 `15s`，宿主暂时离线或繁忙时按退避策略自动重试投递。
- **条件触发（`notify.when`）**：
  - `code`：运行于隔离 GraalJS 沙箱的异步判定逻辑（上限受请求限额保护，可使用 `tools.*`，无 Node/Bun 模块）。当返回**非空字符串**（UTF-8 上限 `64 KiB`）时视为条件达成并将该字符串投递至目标会话；返回空字符串、`null` 或无返回值时继续等待下一轮探测。
  - `every`（探测间隔，默认 `15s`）、`delay`（首次探测前延迟，默认 `0ms`）、`once`（默认 `true`，触发一次后自动结束；设为 `false` 则持续重复监控）、`timeout`（触发器总存活有效期，省略时不过期）、`cpu`（默认 `2s`）、`scriptTimeout`（默认 `30s`）及可选逻辑资源声明 `resource`。
- **定时提醒（`notify.at`）**：
  - 接收目标时间 `at`（ISO-8601 绝对时间戳或以 `+` 开头的相对时长）与非空白提醒正文 `message`（上限 `64 KiB`），到期后向当前会话一次性投递并结束。
- **查询与取消（`notify.list` / `notify.cancel`）**：
  - `list` 的 `activeOnly` 默认 `false`；不再需要等待的触发器应按返回的 `ntf_` 前缀 `id` 及时调用 `cancel` 释放配额。

## 错误码与排障建议

- `400`（`invalid_notify`）：会话标识格式不受支持、时间表达式非法或消息正文为空。
- `404`（`notify_not_found`）：触发器 `id` 不存在，或投递时目标会话已被删除。
- `409`（`notify_offline`）：目标 OpenCode 服务或 Antigravity 守护进程当前未启动（后台触发器会自动按重试策略等待恢复）。
- `413`（`notify_limit`）/ `429`（`notify_busy`）：消息或脚本体积超限，或活动触发器数量已达 `maxActiveTriggers` 上限（先通过 `list` 排查并用 `cancel` 清理冗余项）。
- `502`（`delivery_error`）/ `503`（`notify_closed`）：上游会话运行时拒绝接收或通知服务正在关闭。
