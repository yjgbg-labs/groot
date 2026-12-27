---
name: cast
description: 查看、控制或管理手机无线投屏接收器与当前投屏播放会话时使用
---

# 手机无线投屏接收器

当用户询问当前客厅电视的投屏内容与进度、免掏手机直接通过语音或指令控制正在投屏的视频（暂停、快进倒退、调音量、倍速、结束投屏），或者需要动态开关投屏发现广播、修改手机端搜索到的电视投屏名称时，使用本 skill。由 AI 主动输入地址发起的媒体播放归属 `mpv` skill，主动打开大屏版 B 站客户端刷弹幕归属 `gamescope` skill，投屏窗口的分屏与画中画编排归属 `sway` skill。

## 核心架构与自动导播机制

- 统一通过 Groot 服务端的 `cast` 命名空间（`status`、`control`、`stop`、`receiver`）执行，调用前按需检索最新工具签名。
- **常驻双协议兼容**：服务端后台常驻监听 UDP `239.255.255.250:1900` SSDP 组播与 HTTP 控制端口（默认优先绑定 `9960`，占用时自动回退 `9958` 或系统分配端口），同时实现标准 UPnP/DLNA（`MediaRenderer:1` 的 `AVTransport`、`RenderingControl`、`ConnectionManager` SOAP 与 GENA 事件订阅）以及哔哩哔哩手机端 `NirvanaControl:3`（`NVA/1.0` `/projection` 二进制长连接协议，支持高码率画质切换、倍速同步与历史进度续播），并对腾讯视频 CDN 自动剔除外部 `Referer` 防止 `403` 拒流。
- **零大模型介入的毫秒级自动联动**：
  1. 手机点击投屏瞬间，服务端自动通过 `adb` 唤醒配置的电视目标（默认 `xiaomitv`）并确保切入 `HDMI 1` 输入源；
  2. 若检测到正在运行的 `gamescope` 游戏容器，自动冻结挂起以保留游戏进度并释放显卡与音频；
  3. 驱动共享 `mpv` 模块下名为 `cast` 的实例（固定 `windowClass` 为 `groot-mpv-cast`）硬解拉流，并自动调用 `sway` 全屏切上 `stage` 台面；
  4. 单集自然播完（`eof`）时立即向手机推送 `STOPPED` 状态以触发腾讯视频等 App 自动连播下一集；若超过宽限期（默认 `5s`）无新集接入或手机主动退出投屏，则自动关闭 `cast` 播放实例并撤下台面。
- **双向状态同步**：投屏进行中优先使用 `cast` 的 `control` 与 `stop`（而非直接操作底层 `mpv`），以便服务端在调整播放器的同时向手机端实时回推 GENA 与 `NVA/1.0` 状态帧，使手机 App 界面上的播放键、倍速与进度条保持同步。若需把正在投屏的画面缩为右下角画中画或与网页分屏，直接将 `groot-mpv-cast` 作为 `target` 传给 `sway` 模块即可。

## 关键参数、默认值与配置边界

- **热加载配置（`$GROOT_HOME/application.conf` 的 `cast` 段）与持久化**：
  - `enabled` 默认 `true`；`deviceName` 默认 `Groot投屏`；通过 `receiver` 命令动态修改的开关状态与设备名称持久化于 KV 键 `cast:receiver`（落盘于 `$GROOT_HOME/kv.jsonl`），跨重启自动生效。
  - `httpPort` 默认 `9960`，`ssdpPort` 默认 `1900`，`bindHost` 默认 `0.0.0.0`，`advertiseIp` 默认留空（自动探测主局域网 IPv4 并随网络变化刷新）。
  - `mpvInstance` 默认 `cast`（对应 `windowClass` 为 `groot-mpv-cast`），`defaultVolume` 默认 `85`（范围 `0`–`100`）。
  - `autoPresent` 默认 `true`，`autoFreezeGamescope` 默认 `true`，`adbTarget` 默认 `xiaomitv`（设为空字符串可禁用自动唤醒），`eofGraceTimeout` 默认 `5s`。
- **平级组合式投屏控制（`control`）**：
  - 无 `action` 参数；所有控制项均为平级可选参数，单次调用至少传入一项，支持多项组合：
    - `paused`：`true` 暂停、`false` 继续播放。
    - `muted`：`true` 静音、`false` 取消静音；`volume`：`0`–`100` 绝对音量或带 `+`/`-` 的相对偏移（这两项在空闲待机期也可预先调整）。
    - `seek`：带 `+`/`-` 的相对秒数或 `MM:SS` 偏移，或无符号绝对时间（秒数、`MM:SS`、`HH:MM:SS`）。
    - `speed`：倍速（`0.25`–`4.0`）；`playlistStep`：`next` 切至手机预下发的下一集、`previous` 回到片头；`osdText` 配合 `osdDurationMs`（默认 `2500` 毫秒）弹出屏显提示。
- **接收器管理（`receiver`）**：
  - 关闭 `enabled` 时会主动发送 `ssdp:byebye` 下线广播并释放监听端口；开启或修改 `deviceName`（`1`–`64` 个可打印字符）后立即重新绑定并广播 `ssdp:alive`。若本机旧版投屏服务暂时占用了 UDP `1900` 端口，`status` 中的 `ssdpOnline` 会如实反映为 `false`，待旧服务停用后重新开启 `receiver` 即可接管。

## 错误码与排障建议

- `400`（`invalid_cast`）：未传入任何控制参数、`seek`/`volume` 格式非法、倍速越界或 `deviceName` 不合法。
- `409`（`cast_inactive`）：当前无活动投屏会话时调用了依赖活动会话的控制项（如 `paused`、`seek`、`speed`、`playlistStep`）。
- `502`（`cast_playback_failed`）：远端投屏视频流失效或底层播放器异常（检查 `status` 返回的 `error` 字段，提示用户在手机端切换清晰度或重投）。
