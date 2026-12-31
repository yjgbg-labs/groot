---
name: mgtv
description: 搜索或播放芒果TV综艺剧集电影、解析1080P直链、读观看历史及终端扫码登录时使用
---

# 芒果TV 协议与播放模块

当用户要求搜索芒果TV综艺、电视剧、电影或动漫，按节目名一键选片上屏播放、按历史进度断点续播并连播后续分期、浏览频道热播片库、解析国内直连 `HLS` 视频流或完成芒果TV终端扫码登录时，使用本 skill。播放中的暂停、快进倒退、音量、倍速与选集切队列归属 `mpv` skill，电视窗口全屏或分屏编排归属 `sway` skill，定制播放编排脚本归属 `command` skill。

## 核心架构与职责边界

- **纯协议驱动与动态播放命令分层**：
  - 编译期 `mgtv` 模块仅负责芒果TV通行证扫码鉴权、签名搜索、分期目录、观看历史、频道片库与国内直连流解析（`login`、`logout`、`whoami`、`search`、`video`、`history`、`feed`、`stream`），不直接依赖 `mpv`、`sway` 或 `decide`。
  - 一键选片与电视播放入口 `mgtv.play` 由 `command` 模块作为预置可热改的 GraalJS 动态命令实时挂载到 `/openapi.json`，组合 `mgtv`（搜索、正片分期与批量取流）、`decide`（节目与季数选优）、`mpv`（直链队列起播）及 `sway`（全屏上屏）完成闭环。
- **免浏览器终端扫码鉴权**：
  - `login` 与 `logout` 仅对终端开放：服务端调用官方通行证网关生成二维码并在终端直接渲染字符画与临时 PNG 图片，手机芒果TV客户端扫码确认后自动换取会话票据与站点 Cookie，持久化至键值存储键 `mgtv:state`（落盘于 `$GROOT_HOME/kv.jsonl`）。
  - 已登录 VIP 账号在解析视频流时自动携带票据与会话状态，直接解锁会员专享剧集与 `1080P` 蓝光流；未登录态仍可正常搜索、浏览片库并播放免费期数的 `720P` 超清流。
- **国内网关直连防代理误伤**：`stream` 固定走国内 `pcweb` 主网关（`abroad` 固定为 `0`）解析明文 `m3u8` 直链，避免外部解析工具访问海外全球域名触发代理分流而导致地区版权拦截（错误码 `40005`）。
- **安全红线**：严禁在回复或日志中输出会话 `ticket` 或明文 Cookie 内容。

## 关键参数、默认值与配置边界

- **热加载配置（`$GROOT_HOME/application.conf` 的 `mgtv` 段）**：
  - `pcwebHost` / `searchHost` / `nucHost` / `piankuHost` / `historyHost`：上游网关地址，默认分别为 `https://pcweb.api.mgtv.com`、`https://mobileso.bz.mgtv.com`、`https://nuc.api.mgtv.com`、`https://pianku.api.mgtv.com` 与 `https://playhistory.bz.mgtv.com`。
  - `defaultQuality`：默认期望画质上限，默认 `fhd`（可选 `sd` 标清 `480P`、`hd` 高清 `576P`、`qhd` 超清 `720P`、`fhd` 蓝光 `1080P`）。
  - `timeout` / `maxResponseBytes`：单次请求超时默认 `20s`，响应体上限默认 `4194304` 字节（4 MiB，范围 `65536`–`16777216`）。
- **搜索、详情、历史、片库与取流原语（`search` / `video` / `history` / `feed` / `stream`）**：
  - `search`：`page` 默认 `1`（`1`–`50`），`limit` 默认 `15`（`1`–`50`）；自动展开多季综艺并剔除站外平台跳转条目，仅返回芒果TV站内可播结果。
  - `video`：`id` 支持单期 `vid`、`cid:` 合集前缀、播放页链接或合集页链接；`includeExtras` 默认 `false`（自动过滤几十秒的抢先预告片，仅保留完整正片分期），已登录时自动匹配该节目在云端观看历史中的续播期数与秒数。
  - `history`：需登录，`limit` 默认 `20`（`1`–`50`），`unfinishedOnly` 默认 `false`。
  - `feed`：`channel` 默认 `variety`（可选 `variety` 综艺、`drama` 电视剧、`movie` 电影、`anime` 动漫、`documentary` 纪录片），`sort` 默认 `hot`（可选 `hot`、`newest`），`limit` 默认 `20`（`1`–`50`）。
  - `stream`：传入 `1`–`20` 个视频标识或链接列表 `ids` 及可选 `quality`，返回明文 `m3u8` 直链、防盗链 `referer`（固定 `https://www.mgtv.com/`）及可选外挂字幕列表 `subtitles`。
- **预置动态播放命令（`mgtv.play`）**：
  - `id` 与 `query` 二选一互斥传入；`resume` 默认 `true`，`autoNext` 默认 `true`，`queueCount` 默认 `5`（范围 `1`–`20`，避免长队列尾部签名直链超时失效）。
  - `mpvName` 默认 `main`（禁止占用投屏保留名 `cast`），`video` 默认 `true`，`present` 默认 `true`，可选覆盖 `episode`（`>= 1`）、`startSec`（`>= 0`）、`quality`、`model`、`volume`（`0`–`150`）与 `speed`（`0.25`–`4.0`）。

## 错误码与排障建议

- `400`（`invalid_mgtv`）：`id` 与 `query` 未二选一、集数越界、站外非芒果链接或误用保留实例名 `cast`。
- `401`（`mgtv_unauthorized`）：查询观看历史时未登录或会话过期，提示用户在终端执行扫码登录。
- `403`（`mgtv_vip_required` / `mgtv_forbidden`）：目标期数为 VIP 专享但当前未登录会员账号，或触发地区版权限制。
- `404` / `422`（`mgtv_not_found` / `mgtv_not_playable`）：节目不存在、决策模型无匹配正片或无可用视频流。
- `429` / `502` / `503` / `504`：上游限流、接口异常、服务不可用或请求超时。
