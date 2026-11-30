---
name: autobot
description: 创建、查询、追发消息、读取对话或归档管理Antigravity的autobot会话时使用
---

# Autobot 会话管理

当需要通过 Groot 服务端在后台创建、列出、查询、唤醒投递消息、读取对话记录、归档或删除本机 Antigravity 独立会话（autobot）时，使用本 skill。当前活跃会话内部临时派发子智能体继续使用宿主内置的 subagent 工具；周期性定时调度归属 `schedule` skill。

## 核心约定

- 统一通过 Groot 服务端的 `autobot` 命名空间执行，调用前先按需检索最新工具签名，不依赖会话终端注入的临时环境变量。
- 服务端自动扫描守护进程目录中的存活 `language_server` 实例，按文件修改时间倒序选择最新实例并支持跨多实例故障转移。
- 回复与日志摘要中严禁输出任何守护进程状态文件中的 `csrfToken` 或其他敏感鉴权字段。

## 配置与本地路径边界

- **热加载配置（`$GROOT_HOME/application.conf` 的 `autobot` 段）**：
  - `daemonDir`：守护进程发现目录，默认空字符串时自动指向 `~/.gemini/antigravity/daemon`（扫描 `ls_*.json` 并校验 `pid` 存活与 `httpPort` 范围 `1`–`65535`）。
  - `brainDir`：会话归档与对话记录根目录，默认空字符串时自动指向 `~/.gemini/antigravity/brain`。
  - `defaultProjectId`：创建会话未显式指定 `projectId` 时的默认项目标识，默认 `default-cli-project`（显式传入空字符串时省略项目绑定）。
  - `defaultModel`：创建会话未显式指定 `model` 时的默认模型，默认空字符串（交由上游默认档位决定）。
  - `timeout`：单次 Connect-RPC 请求超时，默认 `30s`。
  - `maxResponseBytes`：单次上游 JSON 响应体积上限，默认 `4 MiB`（范围 `1 KiB`–`64 MiB`）。

## 关键参数、默认值与执行顺序

- **前置健康检查**：批量编排或外部触发前可先调用 `status` 确认 `online` 为 `true` 及活动守护进程端口。
- **创建与启动（`create`）**：
  - 支持可选 `title`、`model`（如 `pro`、`flash`、`flash_lite` 或完整模型标识）、`projectId`、`environmentId`（设置 `environmentId` 时必须存在非空 `projectId`）与 `tags` 列表。
  - 初始指令支持单字符串 `prompt` 或多段文本数组 `prompts`（每段上限 `64 KiB` UTF-8）；两者均省略时创建空闲待命会话。
  - 若创建时同时传入 `pinned`、`starred` 或 `conversationGroupId`，服务端会在创建成功后自动补发一次元数据更新。
- **列表、状态与对话读取（`list`、`get`、`messages`）**：
  - `list` 的 `pageSize` 默认 `20`（范围 `1`–`100`），`includeArchived` 默认 `false`；支持按 `projectId`、`parentConversationId`、逗号分隔的 `tag` 以及 `runState`（支持简写 `running`、`idle`、`cancelling` 或完整状态名）筛选。
  - `get` 按会话 `id` 返回标题、摘要、实时 `runState`、`running` 布尔标记及本地 `transcriptPath`（存在时返回绝对路径）。
  - `messages` 从会话对应的 `.system_generated/logs/transcript.jsonl` 提取用户提问与助手回复：`limit` 默认 `20`（范围 `1`–`200`），`includeThinking` 默认 `false`，单条文本截断阈值 `maxContentChars` 默认 `4000`（范围 `64`–`65536`）。
- **追发消息与生命周期管理（`send`、`update`、`archive`、`delete`）**：
  - `send` 通过底层 `SendAgentMessage` 协议向已有会话投递非空 `message`（上限 `64 KiB` UTF-8），可唤醒空闲会话或向运行中会话追加指令。
  - 隐藏不再使用的会话优先调用 `archive`（`archived` 默认 `true`）以保留本地记录；`delete` 会永久销毁会话且不可恢复，仅在用户明确要求彻底删除时调用。

## 错误码与失败处理

- `400`（`invalid_autobot`）：会话 `id` 格式非法、分页或截断参数越界、`update` 未提供任何变更字段，或设置 `environmentId` 时缺失 `projectId`。
- `404`（`autobot_not_found`）：目标会话在所有存活守护进程中均不存在，或尚未生成本地 `transcript.jsonl`。
- `409`（`autobot_offline`）：本机未检测到存活的 Antigravity `language_server` 守护进程或端口不可达，停止盲目重试并提示先启动 Antigravity。
- `413`（`autobot_limit`）：单条提示词/消息超过 `64 KiB` 或上游响应超过 `maxResponseBytes`。
- `502`（`autobot_upstream`）/ `504`（`autobot_timeout`）：上游 Connect-RPC 返回异常或请求超时。
