---
name: sway
description: 通过Groot编排Sway工作区上下屏、分屏画中画与屏幕截图时使用
---

# Sway 大屏导播与合成控制

当用户要求查看物理显示器与 Sway 窗口状态、将后台准备好的浏览器或应用窗口切换上屏、编排全屏/分屏/画中画（PiP）布局、撤下或关闭台面窗口、以及截取屏幕或单窗口画面时，使用本 skill。启动网页浏览器归属 `chrome` skill，启动受隔离的游戏或通用图形应用归属 `gamescope` skill，音视频流播放归属 `mpv` skill，手机无线投屏控制归属 `cast` skill，控制电视物理电源与输入源归属 `adb` skill。

## 核心导播模型与职责边界

- 统一通过 Groot 服务端的 `sway` 命名空间（`status`、`present`、`dismiss`、`screenshot`、`command`）执行，调用前按需检索最新工具签名。
- **后台预备与前台切播分离**：所有新创建的图形窗口默认静默落入隐藏的 `backstage` 工作区，不会直接抢占屏幕；待画面加载或交互准备就绪后，统一由 `present` 推上 `stage` 前台工作区，由 `dismiss` 撤回 `backstage` 保活或关闭。
- **`sway` 不托管任何应用进程生命周期**：网页实例由 `chrome` 自管，音视频播放与投屏窗口由 `mpv` / `cast` 自管，游戏与多窗口桌面应用由 `gamescope` 封装为单窗口容器自管，它们仅以窗口节点身份接受 `sway` 排布与切屏。
- **通用窗口定位符（`target` 与 `secondaryTarget`）**：
  - 直接传入窗口类名或应用标识（大小写不敏感，例如 `chrome` 有头实例默认生成的 `groot-chrome-<instanceName>`、`gamescope` 实例固定生成的 `groot-gamescope-<name>`，以及 `mpv` 视频实例固定生成的 `groot-mpv-<name>` / 投屏实例 `groot-mpv-cast`），也可带显式前缀 `class:` 或 `app:`。
  - 支持按进程号 `pid:<pid>`（自动覆盖子孙进程）、按 Sway 全局唯一节点编号 `con:<conId>`（或纯数字）以及按自定义标签 `mark:<mark>` 匹配。

## 关键参数、默认值与配置边界

- **热加载配置（`$GROOT_HOME/application.conf` 的 `sway` 段）**：
  - `socketPath` / `waylandDisplay`：可选覆盖的套接字与显示名，留空时自动在运行目录探测活动 Sway 套接字与 `wayland-*`。
  - `defaultOutput`：默认物理输出名，默认 `HDMI-A-1`（设为 `*` 时匹配任意活动输出）；`status` 会在套接字连通且目标输出在线非空时将 `healthy` 置为 `true`。
  - `stageWorkspace` / `backstageWorkspace`：前台与后台工作区名称，默认分别为 `stage` 与 `backstage`（二者不可相同）。
  - `grimBinary`：截图程序名称或路径，默认 `grim`；`timeout` 默认 `10s`。
  - `maxScreenshotBytes` / `maxInlineBytes`：单张截图文件上限默认 `16777216` 字节（`16 MiB`），开启 `includeBase64` 内联返回时的体积上限默认 `2097152` 字节（`2 MiB`）。
- **上屏编排（`present`）**：
  - `mode` 默认 `fullscreen`（可选 `fullscreen`、`split`、`pip`）；`replaceStage` 默认 `true`（在 `fullscreen` 与 `split` 下自动将原台面窗口退回 `backstage` 保活）。
  - `split` 模式必须提供 `secondaryTarget`，`direction` 默认 `horizontal`（可选 `horizontal`、`vertical`），主窗口占比 `ratio` 默认 `0.5`（范围 `0.1`–`0.9`）。
  - `pip` 模式将 `target` 设为跨工作区置顶悬浮小窗（可选同时传 `secondaryTarget` 指定底层背景主窗口，并自动解除底层窗口独占全屏以免遮挡悬浮层）：`corner` 默认 `bottom_right`（可选 `top_left`、`top_right`、`bottom_left`、`bottom_right`），默认尺寸 `pipWidth` 为 `560`、`pipHeight` 为 `315`、边距 `pipMargin` 为 `24`。
  - 可选 `mark`（`1`–`128` 位可打印字符）在切播同时为目标窗口附加标签。
- **撤下与截图（`dismiss` / `screenshot`）**：
  - `dismiss` 省略 `target` 时一键清空整个 `stage` 台面退回 `backstage`；`close` 默认 `false`（设为 `true` 时通知 Sway 关闭窗口）。
  - `screenshot` 省略 `target` 时截取目标输出最终合成画面，传入 `target` 时自动按该窗口矩形裁剪：`format` 默认 `png`（可选 `png`、`jpeg`），`quality` 默认 `80`（范围 `1`–`100`），可选缩放倍率 `scale`（范围 `0.05`–`4.0`），省略 `outputPath` 时保存至 `$GROOT_HOME/sway/screenshots/`。

## 错误码与排障建议

- `400`（`invalid_sway`）：选择器前缀非法、分屏缺少 `secondaryTarget`、主副窗口指向同一节点或比例参数越界。
- `404`（`sway_not_found`）：目标选择器未匹配到任何存活窗口（先通过 `status` 核对 `backstageWindows` 与 `stageWindows`）。
- `409`（`sway_ambiguous_target`）：选择器同时命中多个窗口（改用响应提示中的精确 `con:<conId>` 消歧）。
- `413`（`sway_limit`）：截图文件超出 `maxScreenshotBytes` 或内联 Base64 超出 `maxInlineBytes`（关闭 `includeBase64` 或调小 `scale` / 改用 `jpeg`）。
- `502`（`sway_ipc_error`）/ `503`（`sway_offline`）/ `504`（`sway_timeout`）：Sway 指令或截图执行失败、Sway 未运行或套接字不可达、以及操作超时。
