---
name: qishui
description: 搜索或播放汽水音乐歌曲、解析加密无损流、管理歌单及车机扫码登录时使用
---

# 汽水音乐车机协议与播放模块

当用户要求搜索汽水音乐单曲或歌单、按歌名一键选曲后台播放、收听个性化推荐流或场景电台（如摸鱼、专注、驾车、助眠）、播放“我喜欢的音乐”或最近播放、查询歌词、解析加密无损音频流及完成车机扫码登录时，使用本 skill。播放中的暂停、切歌、循环、进度与音量调节归属 `mpv` skill，定制播放编排逻辑归属 `command` skill。

## 核心架构与职责边界

- **纯协议驱动与动态播放命令分层**：
  - 编译期 `qishui` 模块仅负责汽水音乐车机开放协议鉴权、曲库查询与加密流解析（`login`、`logout`、`whoami`、`search`、`track`、`modes`、`feed`、`playlists`、`playlist`、`recent`、`like`、`stream`），不直接依赖 `mpv` 或 `decide`。
  - 统一播放入口 `qishui.play` 由 `command` 模块作为预置可热改的 GraalJS 动态命令挂载在 `/openapi.json` 上，组合 `qishui`（召回与 `stream` 批量取流解密钥）、`decide`（关键词搜歌选优）与 `mpv`（无窗后台单曲级 CENC 硬解队列）完成播放。
- **车机双通道鉴权与免浏览器登录**：
  - 登录与退出仅对终端开放：扫码确认后服务端本地生成 `ECDSA P-256` 密钥对完成 `bd-ticket-guard` 换票，持久化至键值存储键 `qishui:state`（落盘于 `$GROOT_HOME/kv.jsonl`），并在剩余不足 `1` 小时时自动静默续期。
  - 个人资产与红心接口走 `bd-ticket-guard` 签名；曲库搜索、电台与取流接口走客户端令牌并在 `common_params.user_id` 携带已登录账号标识，直接解锁 SVIP 完整版 `24-bit` 无损 `FLAC` 流（未登录态亦可匿名搜索与试听）。
- **安全红线**：严禁在回复或日志中输出票据、私钥、授权码或明文解密密钥。

## 关键参数、默认值与配置边界

- **热加载配置（`$GROOT_HOME/application.conf` 的 `qishui` 段）**：
  - `openQishuiHost` / `openDouyinHost` / `openClientHost` / `lunaHost`：上游网关地址，默认分别为 `https://open.qishui.com`、`https://open.douyin.com`、`https://open-client.douyin.com` 与 `https://beta-luna.douyin.com`。
  - `defaultQuality`：默认期望音质上限，默认 `lossless`（可选 `standard`、`high`、`lossless`、`hires`）。
  - `timeout` / `maxResponseBytes`：单次请求超时默认 `20s`，响应体上限默认 `4194304` 字节（4 MiB，范围 `65536`–`16777216`）。
- **曲库查询与批量取流原语（`search` / `modes` / `feed` / `playlists` / `playlist` / `recent` / `stream`）**：
  - `search`：`kind` 默认 `track`（可选 `playlist`），`limit` 默认 `15`（`1`–`50`），`offset` 默认 `0`（`0`–`500`）；结果同时返回 `tracks` 与 `playlists` 两个数组，曲目项携带结构化歌手列表 `artists`、可播状态 `playable`（`full`、`preview`、`locked`、`unknown`）、可用音质 `qualities` 及收藏评论热度供决策脚本选优。
  - `feed`：可选传入来自 `modes` 的 `sceneId`，`limit` 默认 `15`（`1`–`30`），`reset` 默认 `false`。
  - `playlist`：除数字歌单标识与分享链接外，支持别名 `liked` 直接读取“我的喜欢”（`limit` 默认 `30`，范围 `1`–`100`）。
  - `stream`：传入 `1`–`50` 个曲目标识或分享链接列表 `ids` 及可选 `quality`，并发解析出可播直链 `url`、由 `spade_a` 实时还原的 `32` 位十六进制 `AES-128` 密钥 `decryptionKey`、编码格式与是否仅为试听片段 `previewOnly`。
- **预置动态播放命令（`qishui.play`）**：
  - 四个严格正交的互斥播放目标择一传入：`track`（单曲数字标识或单曲分享链接）、`playlist`（歌单标识、歌单分享链接、`liked`“我的喜欢”或 `recent`“最近播放”）、`query`（搜歌关键词，可选 `model` 覆盖决策模型）、或 `feed`（传 `default` 播个性化电台，或传来自 `modes` 的数字 `sceneId` / 场景名称）。
  - `count` 默认 `15`（`1`–`50`），`append` 默认 `false`，`mpvName` 默认 `music`（禁止使用保留名 `cast`），`video` 默认 `false`（纯后台音乐不建窗口），可选覆盖 `quality`、`volume`（`0`–`150`）与 `loop`（`none`、`track`、`playlist`）。

## 错误码与排障建议

- `400`（`invalid_qishui`）：播放目标未四选一、标识符非法或误用保留实例名 `cast`。
- `401` / `403`（`qishui_unauthorized` / `qishui_forbidden`）：访问个人歌单或红心时未登录或票据失效，提示用户在终端扫码登录。
- `404` / `422`（`qishui_not_found` / `qishui_not_playable`）：曲目不存在、决策模型无匹配项或无可用音频流。
- `429` / `502` / `503` / `504`：上游限流、网关异常、下游服务不可用或超时。
