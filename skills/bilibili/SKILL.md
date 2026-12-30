---
name: bilibili
description: 搜索B站视频番剧、查询分P合集、读取历史动态或自动连播分P时使用
---

# Bilibili 搜索、详情、动态与自动分 P 连播

当用户需要搜索 B 站视频、番剧或电影电视剧，查询指定 `BV` / `av` / `ss` / `ep` 的完整元信息、多 P 列表、UP 主合集与观看进度，读取个人观看历史、首页推荐、关注动态与全站热门，或直接一键搜选并连播后续分 P / 番剧剧集 / 合集时，使用本 skill。播放期间的暂停、快进倒退、倍速、音量与上下集切播归属 `mpv` skill，自定义分屏与画中画归属 `sway` skill，扫码登录归属 `chrome` 实例，定制播放编排脚本归属 `command` skill。

## 核心模型与分层边界

- **纯数据驱动与动态播放命令分层**：
  - 编译期 `bilibili` 模块仅提供正交的纯数据读取能力（`search`、`video`、`history`、`feed`），不直接耦合播放器、窗口管理器或决策引擎。
  - 一键搜选与多 P 自动连播入口 `bilibili.play` 由 `command` 模块作为预置可热改的 GraalJS 动态命令挂载在 `/openapi.json` 上，串联 `bilibili`、`decide`、`mpv` 与 `sway` 完成端到端播放；若用户希望调整自动开电视、冻结游戏或画中画上屏策略，可直接通过 `command` 模块热更新该命令。
- **零 Chrome 进程 Cookie 复用与自动 WBI 签名**：
  - 服务端以临时快照只读解析受管 Chrome 实例（默认 `bilibili`）的 SQLite Cookie 库（自动解密 Linux `v10` 并兼容 `meta` 版本 `24+` 域名摘要前缀），无需启动浏览器即可携带大会员登录态，并按文件修改时间热刷新。
  - 自动缓存 `/x/web-interface/nav` 的 WBI 密钥（默认 `6h`），遇签名过期自动单次重签重试。
- **安全红线**：严禁在回复、日志或中间输出中打印 `SESSDATA`、`bili_jct` 等任何 Cookie 明文。

## 关键参数、默认值与配置边界

- **热加载配置（`$GROOT_HOME/application.conf` 的 `bilibili` 段）**：
  - `apiBaseUrl`：默认 `https://api.bilibili.com`。
  - `chromeInstance`：默认 `bilibili`（读取 `$GROOT_HOME/chrome/instances/bilibili/profile/Default/Cookies`）；可通过 `cookiesDbPath` 显式覆盖路径。
  - `timeout` / `wbiCacheTtl` / `maxResponseBytes`：请求超时默认 `20s`，WBI 缓存默认 `6h`，单次响应上限默认 `4 MiB`（范围 `4 KiB`–`32 MiB`）。
- **搜索（`search`）与详情（`video`）**：
  - `search`：`keyword` 必填（`1`–`128` 字符）；`kind` 默认 `video`（可选番剧 `bangumi`、影视纪录片 `media`）；`order` 在 `video` 下默认 `totalrank`（可选 `click`、`pubdate`、`dm`、`stow`）；`page` 默认 `1`（`1`–`50`），`limit` 默认 `15`（`1`–`50`）。
  - `video`：`id` 支持 `BV`、`av`、数字 `aid`、`ss`、`ep`、`bilibili.com` 链接及 `b23.tv` 短链；返回总时长、评分、账号已看秒数 `progressSec` 与分集号 `lastPlayPage`、链接携带的目标分集 `requestedPage`、`pages` 分集列表及 UP 主合集 `seasonEpisodes`。
- **观看历史（`history`）与信息流（`feed`）**：
  - `history` 需登录态，`limit` 默认 `20`（`1`–`50`），`business` 默认 `all`（可选 `archive`、`pgc`、`live`），用 `max`、`viewAt`、`cursorBusiness` 翻页。
  - `feed` 的 `source` 默认 `recommend`（可选需登录态的 `following` 及 `popular`），`limit` 默认 `15`（`1`–`30`），`page` 默认 `1`（`1`–`50`）。
- **预置动态播放命令（`bilibili.play`）**：
  - `id` 与 `query` 互斥二选一：传 `query` 时并发召回 `media` / `bangumi` / `video` 候选并经 `decide` 选出最佳正片（可选 `model` 临时覆盖决策模型）。
  - `resume` 默认 `true`（未传 `page` / `startSec` 时自动按 `lastPlayPage` 与 `progressSec` 续播），`autoNext` 默认 `true`（自动将后续分 P / 番剧剧集排入 `mpv` 队列，最多 `256` 项），`includeSeason` 默认 `true`（顺延排入 UP 主合集后续稿件）。
  - `mpvName` 默认 `main`（禁止使用保留名 `cast`），`video` 默认 `true`，`present` 默认 `true`（自动将 `groot-mpv-<mpvName>` 全屏推上 Sway `stage`），可选 `volume`（`0`–`150`）与 `speed`（`0.25`–`4.0`）。

## 错误码与排障建议

- `400`（`invalid_bilibili`）：`id` 与 `query` 未二选一、格式非法、`page` 越界或误传保留实例名 `cast`。
- `401`（`bilibili_unauthorized`）：缺少有效 `SESSDATA` 登录态，引导用户打开 `bilibili` Chrome 实例扫码登录。
- `403` / `404`（`bilibili_forbidden` / `bilibili_not_found`）：稿件不存在、决策模型判定无匹配正片或受权限限制。
- `413` / `429` / `502` / `504`：响应超限、触发风控限流、上游异常或请求超时。
