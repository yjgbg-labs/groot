---
name: widget
description: 修改或排查Groot状态监控项及OpenCode右侧栏面板时使用
---

# Groot 状态面板（OpenCode 右侧栏）

当用户提到“状态面板”、“监控项”或 `widget`，并要求增删改监控条目、修改 OpenCode TUI 右侧栏展示逻辑或排查同步问题时使用本 skill。

## 运行时接口与关键参数

日常读写监控项统一通过 Groot 服务端的 `widget` 命名空间完成（调用前按需检索签名）：

- **可用命令**：`widget.show`（读取全部排序后条目）、`widget.set`（创建或替换指定 `key` 的条目）、`widget.delete`（删除指定 `key` 的条目）、`widget.subscribe`（CLI SSE 实时快照流）。
- **监控项字段**：
  - `key`：`1`–`128` 字符的唯一标识（`[A-Za-z0-9][A-Za-z0-9._-]{0,127}`）。
  - `label`：左侧单行标题（去除首尾空白后 `1`–`24` 个 Unicode 码点）。
  - `value`：右侧单行纯文本（与 `label` 合计不超过 `40` 个码点；省略或空白时右侧显示单色圆点 `●`）。
  - `color`：`red`、`yellow` 或 `green`（默认 `green`，仅作用于右侧 `value` 的字体颜色，左侧 `label` 保持默认文本色）。
  - `order`：排序整数（越小越靠前，同 `order` 按 `key` 字典序排列）。
- **实时同步链路**：
  1. Groot 服务端将状态持久化在 KV 键 `widget:state`（`$GROOT_HOME/kv.jsonl`），通过 `GET /widget/subscribe` 推送完整快照（首次连接即推、状态变化即推、空闲每 `15` 秒心跳）。
  2. OpenCode Server 插件（`plugins/opencode/src/index.ts` + `widget-sync.ts`）维护单条本地 SSE 订阅（带 `45` 秒看门狗与指数退避重连），并通过 OpenCode Plugin RPC（`GrootWidgetRpc`，`id: "groot"`）暴露 `snapshot` 方法与 `updated` 事件。
  3. OpenCode TUI 插件（`plugins/opencode/src/tui.tsx`）通过 `append: "sidebar.content"` 挂载到会话右侧栏 `Context` 下方，每条数据固定单行展示（左侧 `label` 固定默认色不缩放，右侧 `value` 按 `color` 着色并在超出侧边栏宽度时自动截断为省略号，且按 `key` 细粒度信号原地仅刷新变化的 `value`）；断联时保留最后快照并提示橙色 `offline`。

## 源码位置与约束

- **服务端实现**：`server/src/main/scala/groot/widget/`（`Models.scala`、`WidgetService.scala`、`WidgetModule.scala` 及 `WidgetSuite.scala`）。
- **OpenCode 插件实现**：`plugins/opencode/src/`（`index.ts`、`widget-sync.ts`、`rpc.ts`、`tui.tsx`）及 `plugins/opencode/test/`。
- **跨宿主兼容约束**：
  - `tui.tsx` 与 `rpc.ts` 直接随插件目录 `$OPENCODE_PLUGIN_DIR/groot/` 交付给 OpenCode TUI 与 `opencode-native` JS Host 运行，**不得引入第三方 npm 运行时依赖**（仅允许引用宿主内置的 `@opencode/plugin/tui`、`solid-js` 及纯类型 `import type`）。
  - 修改快照数据结构时，必须同步更新 Scala `WidgetSnapshot`、`plugins/opencode/src/rpc.ts` 及双端测试。

## 修改与验收流程

1. 严格遵守仓库 worktree 分支流程，先阅读涉及的服务端与 `plugins/opencode` 源码及现有测试。
2. 服务端改动通过 `mise run server-test`（部署用 `mise run server-deploy`）验证；OpenCode 插件改动通过 `mise run opencode-test`（部署用 `mise run opencode-deploy`）验证。
3. **运行态核验**：
   - 调用 `widget.show` 确认服务端监控项正常。
   - 检查 `opencode plugin list` / `opencode-native plugin list` 确认 `groot` 插件加载自 `$OPENCODE_PLUGIN_DIR/groot`。
   - 调用一次 `widget.set` 更新测试条目，确认 OpenCode TUI 右侧栏实时刷新，测试完毕后用 `widget.delete` 清理测试条目。
