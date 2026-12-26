---
name: widget
description: 修改或排查Groot状态监控项及OpenCode右侧栏面板时使用
---

# Groot 状态面板（OpenCode 右侧栏）

当用户提到“状态面板”、“监控项”或 `widget`，并要求增删改监控条目、修改 OpenCode TUI 右侧栏展示逻辑或排查同步问题时使用本 skill。

## 运行时接口与关键参数

日常读写监控项统一通过 Groot 服务端的 `widget` 命名空间完成（调用前按需检索签名）：

- **可用操作**：`widget.show`（读取全部排序后条目）、`widget.set`（创建或替换指定 `key` 的条目）、`widget.delete`（删除指定 `key` 的条目）、`widget.subscribe`（仅面向终端暴露的 SSE 实时快照流）。
- **监控项字段与限制**：
  - `key`：`1`–`128` 字符的唯一标识，仅允许 ASCII 字母、数字、点、下划线或连字符，且首字符必须为字母或数字。
  - `label`：左侧单行标题，去除首尾空白后 `1`–`24` 个 Unicode 码点，不含控制字符。
  - `value`：右侧单行纯文本，与 `label` 合计不超过 `40` 个码点；省略或空白时右侧显示单色圆点。
  - `color`：取值为 `red`、`yellow` 或 `green`（默认 `green`），仅作用于右侧 `value` 的字体颜色，左侧 `label` 保持默认文本色。
  - `order`：排序整数（默认 `0`，越小越靠前，同 `order` 按 `key` 字典序排列）。
  - 容量上限：最多保存 `256` 项，持久化状态快照上限 `512 KiB`。
- **实时同步链路**：
  1. Groot 服务端将状态持久化在 KV 键 `widget:state`（`$GROOT_HOME/kv.jsonl`），通过 `/widget/subscribe` 推送完整快照（首次连接即推、状态变化即推、空闲默认每 `15s` 心跳保活）。
  2. OpenCode Server 插件维护单条本地 SSE 长连接（含 `45` 秒无数据超时看门狗与 `1`–`30` 秒指数退避重连，心跳 `revision` 未变时不重复广播），并通过插件 RPC（标识 `groot`）对外提供 `snapshot` 查询与 `updated` 变更事件。
  3. OpenCode TUI 插件追加挂载到会话右侧栏 `sidebar.content`（位于 `Context` 区块下方），无外层标题或折叠栏、无左侧指示灯，每条数据固定单行展示（右侧 `value` 超出侧边栏宽度时自动截断为省略号，并按 `key` 细粒度信号原地仅刷新变化的 `value`）；断联时保留最后快照并提示橙色 `offline`。

## 源码位置与约束

- **服务端实现**：`server/src/main/scala/groot/widget/` 及对应测试套件。
- **OpenCode 插件实现**：`plugins/opencode/src/`（Server 入口、SSE 同步器、RPC 契约与 TUI 右侧栏视图）及 `plugins/opencode/test/`，部署目标为 `$OPENCODE_PLUGIN_DIR/groot/` 目录包。
- **跨宿主兼容约束**：
  - TUI 视图与 RPC 契约文件直接交付给 OpenCode TUI 与 `opencode-native` 的沙箱 JS Host 运行，**不得引入第三方 npm 运行时依赖**，仅允许引用宿主内置的插件 TUI 模块、`solid-js` 及纯类型导入。
  - 修改快照数据结构时，必须同步更新服务端 Scala 模型、插件 RPC 契约及双端测试。

## 修改与验收流程

1. 严格遵守仓库 worktree 分支流程，先阅读涉及的服务端与 `plugins/opencode` 源码及现有测试。
2. 遵循 `mise` skill 通过项目 `mise.toml` 中对应的服务端与 OpenCode 插件测试及部署任务完成自动化验证与安装。
3. **运行态核验**：读取当前监控项列表与插件已加载状态，写入一次测试状态更新确认会话右侧栏单行实时刷新，验证完毕后删除测试条目并检查客户端日志无报错。
