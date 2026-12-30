---
name: qishui
description: 搜索或播放汽水音乐歌曲、推荐电台、收藏歌单及车机扫码登录时使用
---

# 汽水音乐车机播放模块

当用户要求搜索汽水音乐单曲或歌单、按歌名一键选曲后台播放、收听个性化推荐流或场景电台（如摸鱼、专注、驾车、助眠）、播放“我喜欢的音乐”或最近播放、查询歌曲歌词及完成车机协议扫码登录时，使用本 skill。播放中的暂停、切歌、循环、进度与音量调节归属 `mpv` skill。

## 核心架构与职责边界

- 统一通过 Groot 服务端的 `qishui` 命名空间（`login`、`logout`、`whoami`、`search`、`track`、`modes`、`feed`、`playlists`、`playlist`、`recent`、`like`、`play`）执行，调用前按需检索最新工具签名。
- **车机开放协议与免浏览器鉴权**：
  - 全链路走汽水音乐智能车机协议，无需启动浏览器或提取网页 Cookie。
  - 未登录状态下即可自动换取匿名客户端令牌，直接调用曲库搜索、曲目详情与歌词、场景电台列表、推荐电台流以及非会员限制曲目的无损流播放。
  - 登录与退出接口仅暴露给终端客户端：登录时在终端通过 SSE 实时渲染二维码，使用手机抖音（或汽水音乐）扫码确认后，服务端自动生成本地 `ECDSA P-256` 密钥对与证书请求，完成 `bd-ticket-guard` 换票并将凭证持久化至共享键值存储键 `qishui:state`（落盘于 `$GROOT_HOME/kv.jsonl`）。已登录状态下解锁会员完整版曲目、个人歌单、“我的喜欢”、最近播放与红心收藏，并在票据临近过期（剩余不足 `1` 小时）或触发鉴权失效时自动静默续期。
- **原生无损 CENC 流式硬解与后台音乐隔离**：
  - 汽水车机下发的加密音频流（含 `24-bit` 无损 `FLAC` 与高码率 `AAC`）由服务端在内存中将 `spade_a` 实时解码为 `32` 位十六进制 `AES-128` 密钥，按单曲粒度挂载至 `mpv` 解封装器的 `decryption_key` 与曲目标题属性直接流式硬解，零临时文件落盘、零重编码损耗。
  - `play` 默认使用独立播放器实例名称 `music` 且默认将 `video` 设为 `false`（无窗纯后台音频），与主屏看剧实例 `main` 及手机投屏实例 `cast` 完全隔离，不创建窗口也不打断当前屏幕上的游戏或画面。
- **System-1 一键搜歌选曲**：
  - `play` 支持通过 `query` 一步完成曲库召回、本地 `decide` 决策模型选优（结合完整可播状态、无损音质标记、收藏评论热度与歌手匹配度过滤试听残片及无关翻唱）并直接送入 `mpv` 播放。

## 关键参数、默认值与配置边界

- **热加载配置（`$GROOT_HOME/application.conf` 的 `qishui` 段）**：
  - `openQishuiHost` / `openDouyinHost` / `openClientHost` / `lunaHost`：上游网关地址，默认分别为 `https://open.qishui.com`、`https://open.douyin.com`、`https://open-client.douyin.com` 与 `https://beta-luna.douyin.com`。
  - `defaultQuality`：默认期望音质上限，默认 `lossless`（可选 `standard`、`high`、`lossless`、`hires`，按不超过上限的最高可用完整流自动择优）。
  - `defaultMpvName`：默认目标 `mpv` 实例名称，默认 `music`（禁止使用投屏保留名 `cast`）。
  - `timeout` / `maxResponseBytes`：单次上游请求超时默认 `20s`，单次响应体上限默认 `4194304` 字节（4 MiB，范围 `65536`–`16777216`）。
- **搜索、推荐与个人曲库（`search` / `modes` / `feed` / `playlists` / `playlist` / `recent` / `like`）**：
  - `search` 的 `kind` 默认 `track`（可选 `track`、`playlist`），`limit` 默认 `15`（范围 `1`–`50`），`offset` 默认 `0`（范围 `0`–`500`）。
  - `feed` 可选传入来自 `modes` 的 `sceneId`（省略时拉取默认个性化电台），`limit` 默认 `15`（范围 `1`–`30`），`reset` 默认 `false`。
  - `playlist` 的 `id` 除支持数字歌单标识与分享链接外，还支持传入别名 `liked` 直接读取当前账号的“我的喜欢”歌单（`limit` 默认 `30`，范围 `1`–`100`）。
- **统一播放入口（`play`）**：
  - 每次调用从四类互斥目标中择一传入：
    - `id`：单曲数字标识、分享链接、`liked`（播放“我的喜欢”）、`recent`（播放最近听过）或带 `playlist:` 前缀的歌单标识。
    - `playlistId`：歌单数字标识、歌单分享链接或 `liked`。
    - `query`：搜歌关键词（`1`–`128` 字符），可选 `model` 临时覆盖决策模型。
    - `feed`（设为 `true`）或 `sceneId`：直接排队播放个性化推荐流或指定场景电台。
  - 队列与播放器参数：`count` 默认 `15`（多曲源单次入队上限，范围 `1`–`50`），`append` 默认 `false`（设为 `true` 时追加至现有队列末尾），`video` 默认 `false`，可选覆盖 `quality`、`mpvName`、`volume`（`0`–`150`）与 `loop`（`none`、`track`、`playlist`）。

## 错误码与排障建议

- `400`（`invalid_qishui`）：未指定或同时指定了多个互斥播放目标、标识符格式非法、或误用保留实例名 `cast`。
- `401`（`qishui_unauthorized`）/ `403`（`qishui_forbidden`）：访问个人歌单、最近播放或红心收藏时未登录或票据失效，提示用户在终端执行登录命令扫码授权。
- `404`（`qishui_not_found`）/ `422`（`qishui_not_playable`）：曲目或歌单不存在、决策模型判定无匹配项，或目标曲目在当前登录态下无可用音频流。
- `429`（`qishui_rate_limited`）/ `502`（`qishui_upstream`）/ `503`（`qishui_unavailable`）/ `504`（`qishui_timeout`）：上游限流、网关异常、本地 `mpv` 或 `decide` 服务不可用，或扫码等待超时。
