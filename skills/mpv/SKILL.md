---
name: mpv
description: 通过Groot托管mpv播放音视频流、加密单曲歌单或控制播放进度与音量时使用
---

# MPV 音视频播放引擎

当用户要求在电视或本机播放本地音视频文件、网络直链、HLS/RTSP 直播流、多集播放列表或纯后台音乐，以及对正在播放的实例执行暂停、快进倒退、倍速、音量、音轨字幕或屏显提示控制时，使用本 skill。视频窗口的上下屏切播、分屏与画中画归属 `sway` skill；手机 App 发起的无线投屏状态与协议控制归属 `cast` skill。

## 核心模型与职责边界

- 统一通过 Groot 服务端的 `mpv` 命名空间（`play`、`control`、`status`、`list`、`stop`、`ipc`）执行，调用前按需检索最新工具签名。
- **有窗视频与无窗音频正交共存**：
  - `video` 为 `true`（默认）时，自动注入固定窗口标识 `groot-mpv-<name>`（`windowClass` 与 Wayland `app_id` 一致），启动后新窗口静默落入 Sway 的 `backstage` 后台，再将该 `windowClass` 交给 `sway` 模块推上 `stage` 台面。
  - `video` 为 `false` 时，禁用视频渲染与窗口创建，作为纯后台音频播放器运行，不会干扰当前台面上的游戏或画面。
- **同名实例原地无缝复用**：对已在运行且 `video` 模式一致的同名实例再次调用 `play` 时，服务端直接通过 Unix Domain Socket JSON IPC 原地切换或追加媒体流，不销毁重建窗口（分屏或画中画场景零闪烁），并在非追加模式下自动清空上一条流遗留的防盗链请求头与强制标题。
- **网络自动重连与 B 站登录态联动**：所有受管实例默认开启底层 FFmpeg HTTP 断流自动重连；当 `ytdl` 为 `true` 且目标地址属于 B 站域名时，若本机存在受管 `bilibili` Chrome 实例 Cookie 库，服务端会自动挂载该登录态并补齐防盗链 `Referer` 以直接解锁 `4K` / 大会员画质。

## 关键参数、默认值与配置边界

- **热加载配置（`$GROOT_HOME/application.conf` 的 `mpv` 段）**：
  - `binary`：可执行文件路径，默认 `/usr/bin/mpv`。
  - `swaySocketPath` / `waylandDisplay` / `x11Display`：可选宿主显示连接覆盖项，留空时自动探测当前活动 Sway 会话。
  - `defaultVolume`：新建实例初始音量百分比，默认 `85`（范围 `0`–`150`）。
  - `maxInstances` / `maxLogLines` / `ipcTimeout` / `stopTimeout`：并发实例上限默认 `16`（范围 `1`–`128`），环形日志缓存默认 `128` 行（范围 `8`–`2000`），单次 IPC 超时默认 `5s`，停止等待超时默认 `3s`。
- **播放与队列加载（`play`）**：
  - `name` 默认 `main`（`1`–`64` 位字母、数字、点、下划线或连字符，以字母或数字开头；手机投屏固定占用名称 `cast`）。
  - 媒体输入通过 `urls`（普通地址字符串列表）和/或 `items`（单曲级精细配置列表）提供，两者合计 `1`–`256` 项：`items` 中每项除必填 `url` 外，支持按单曲独立指定显示标题 `title`、`32` 位十六进制 `AES-128` CENC 解密密钥 `decryptionKey`（自动挂载至解封装器直接流式硬解加密无损音频）、单曲级 `ytdl` 开关及最多 `16` 项底层单文件属性映射 `options`。
  - `append` 默认 `false`（首项立即替换当前播放，其余项按序入队）；设为 `true` 时整批追加到现有播放队列末尾。
  - `ytdl` 默认 `true`（直链或已知流媒体可设为 `false` 跳过解析探测以加速起播）；可选 `title`、`startSec`（`>= 0`）、`volume`（`0`–`150`）、`muted`、`speed`（`0.25`–`4.0`）、`loop`（`none`、`track`、`playlist`）、`userAgent`、`headers`（最多 `64` 项防盗链请求头映射，如 `Referer`）、外挂字幕 `subFile` 及窗口就绪等待 `waitWindowMs`（默认 `5000` 毫秒，范围 `0`–`30000`）。
- **平级组合式控制（`control`）**：
  - 无主动作枚举字段；每个控制参数均为独立可选控制项，每次调用至少传入其中一项，也可在单次调用中组合多项同步生效：
    - `paused`：`true` 暂停、`false` 继续播放（幂等布尔值）。
    - `muted`：`true` 静音、`false` 取消静音（幂等布尔值）。
    - `volume`：无符号数字字符串设为绝对音量（`0`–`150`），带 `+` 或 `-` 前缀表示基于当前音量的相对增减偏移。
    - `seek`：带 `+` 或 `-` 前缀表示相对快进或倒退偏移（支持秒数或 `MM:SS`），无符号字符串表示跳转至绝对时间点（支持纯秒数、`MM:SS` 或 `HH:MM:SS`）。
    - `speed`：倍速（`0.25`–`4.0`）；`loop`：循环模式（`none`、`track`、`playlist`）；`playlistStep`：切队列（`next`、`previous`）。
    - `audioTrack` / `subTrack`：切换音轨或字幕轨编号（传 `0` 关闭对应轨道）；`osdText` 配合 `osdDurationMs`（默认 `2500` 毫秒，范围 `100`–`60000`）在画面弹出屏显文字。
- **状态、列表、停止与底层透传（`status` / `list` / `stop` / `ipc`）**：
  - `status` 的 `includeTracks`、`includePlaylist`、`includeLogs` 默认均为 `false`，仅在需要选轨或核查队列时按需开启以保持响应紧凑。
  - 常规控制优先使用 `control`；仅在查询冷门底层属性或执行特殊滤镜指令时才使用 `ipc` 透传原生 JSON IPC 指令数组（`1`–`64` 项）。

## 错误码与排障建议

- `400`（`invalid_mpv`）：`urls` 为空、`seek` 或 `volume` 表达式格式非法、倍速越界，或 `control` 未传任何控制项。
- `404`（`mpv_not_found`）：指定 `name` 的播放器实例未在运行。
- `409`（`mpv_conflict`）：并发运行实例数已达 `maxInstances` 上限。
- `502` / `504`（`mpv_start_failed` / `mpv_ipc_error` / `mpv_timeout`）：进程启动即退出、流打开失败或 IPC Socket 响应超时（开启 `includeLogs` 检查输出日志）。
- `503`（`mpv_unavailable`）：缺少 `/usr/bin/mpv` 或在 `video` 为 `true` 时未检测到宿主图形会话。
