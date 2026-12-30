---
name: bilibili
description: 搜索B站视频番剧、查询分P合集、读取历史动态或自动连播分P时使用
---

# Bilibili 搜索、详情、动态与自动分 P 连播

当用户需要搜索 B 站视频、番剧或电影电视剧，查询指定 `BV` / `av` / `ss` / `ep` 的完整元信息、多 P 列表、UP 主合集与观看进度，读取个人观看历史、首页推荐、关注动态与全站热门，或直接按编号一键起播并自动连播后续分 P / 番剧剧集 / 合集时，使用本 skill。播放期间的暂停、快进倒退、倍速、音量与上下集切播归属 `mpv` skill，自定义分屏与画中画归属 `sway` skill，扫码登录归属 `chrome` 实例。

## 核心模型与免进程 Cookie 复用

- 统一通过 Groot 服务端的 `bilibili` 命名空间（`search`、`video`、`play`、`history`、`feed`）执行，调用前按需检索最新工具签名。
- **零 Chrome 进程开销**：服务端直接以临时快照只读方式解析受管 Chrome 实例（默认 `bilibili`）落盘的 Chromium SQLite Cookie 库（自动解密 Linux `v10` 对称加密并兼容 `meta` 版本 `24+` 域名摘要前缀），无需启动任何浏览器进程即可携带大会员登录态访问 B 站接口，且按文件修改时间自动缓存与热刷新。
- **自动 WBI 签名与过期重签**：服务端自动从 `/x/web-interface/nav` 提取并缓存 WBI 密钥（默认缓存 `6h`），遇到上游签名失效时自动单次刷新重试。
- **多 P / 番剧 / 合集懒队列连播（`play`）**：服务端在进程内直接驱动共享 `mpv` 服务，先毫秒级拉取分集元数据，再将带显式分 P 参数（`?p=N`）或番剧单集路径（`epN`）的网页地址列表（最多 `256` 项）批量推入 `mpv` 播放队列。`mpv` 仅在切到对应分集时才按需解析当集新鮮 `4K` 直链，既保证秒开不触发风控，又彻底避免长合集后续剧集的 CDN 签名提前过期。
- **安全红线**：严禁在回复、日志或中间输出中打印 `SESSDATA`、`bili_jct` 等任何 Cookie 明文。

## 关键参数、默认值与配置边界

- **热加载配置（`$GROOT_HOME/application.conf` 的 `bilibili` 段）**：
  - `apiBaseUrl`：上游接口地址，默认 `https://api.bilibili.com`。
  - `chromeInstance`：提供登录 Cookie 的受管 Chrome 实例名，默认 `bilibili`（默认解析 `$GROOT_HOME/chrome/instances/bilibili/profile/Default/Cookies`）；也可通过 `cookiesDbPath` 显式指定 Cookie 库路径。
  - `timeout` / `wbiCacheTtl` / `maxResponseBytes`：单次请求超时默认 `20s`，WBI 签名密钥缓存默认 `6h`，单次解压响应上限默认 `4 MiB`（范围 `4 KiB`–`32 MiB`）。
- **搜索（`search`）**：
  - `keyword` 为必填检索词（`1`–`128` 字符）；标题自动剥离上游高亮 HTML 标签并还原转义字符。
  - `kind` 默认 `video`（UP 主投稿视频），查番剧动漫传 `bangumi`，查电影、纪录片或电视剧传 `media`。
  - `order` 在 `kind` 为 `video` 时生效，默认 `totalrank`（综合），可选 `click`（最多播放）、`pubdate`（最新发布）、`dm`（最多弹幕）、`stow`（最多收藏）；`page` 默认 `1`（`1`–`50`），`limit` 默认 `15`（`1`–`50`）。
- **视频、分 P 与合集详情（`video`）**：
  - `id` 支持 `BV` 号、`av` 号、纯数字 `aid`、番剧季号 `ss`、单集号 `ep`、`bilibili.com` 链接及 `b23.tv` 短链。
  - 返回总时长、计数评分、账号已看秒数 `progressSec` 与对应分集号 `lastPlayPage`、完整的 `pages` 分 P / 番剧剧集列表，以及 UP 主合集 `ugcSeasonId`、`ugcSeasonTitle` 与 `seasonEpisodes`。
- **一键播放、关键词搜选播与分 P 自动连播（`play`）**：
  - `id` 与 `query` 二选一互斥传入：传 `id` 时直接按指定 `BV` / `av` / `ss` / `ep` 或链接起播；传 `query`（`1`–`128` 字符检索词）时，服务端并发召回 `media`、`bangumi`、`video` 三路候选，拼接类型、集数、时长、评分与播放量元数据后交由进程内 `decide` 模块横向挑出最佳正片（自动剔除解说与短视频引流帖，无合适结果返回 `404`），并可通过可选参数 `model` 临时指定决策模型（如切换 `qwen3-1.7b` 或 `qwen3-4b`）。
  - `page`（可选，`>= 1`）显式指定起始分 P 或剧集号；`startSec`（可选，`>= 0`）显式指定起始秒数。
  - `resume` 默认 `true`：未显式传 `page` / `startSec` 时，自动定位到账号上次未看完的 `lastPlayPage` 与 `progressSec` 续播（若上一分 P 已看完且存在下一分 P，自动推进到下一分 P 开头；单集已看完则从头重播）。
  - `autoNext` 默认 `true`（自动将后续分 P 或番剧剧集排入 `mpv` 队列，最多 `256` 项；设为 `false` 仅播当前单集）；`includeSeason` 默认 `true`（当 `autoNext` 为 `true` 且稿件属于 UP 主合集 `ugc_season` 时，顺延将合集内后续稿件一并排入队列）。
  - `mpvName` 默认 `main`（保留名 `cast` 不可用）；`video` 默认 `true`（设为 `false` 以纯后台音频播放）；`present` 默认 `true`（自动将 `groot-mpv-<mpvName>` 全屏推上 Sway `stage` 台面）；可选 `volume`（`0`–`150`）与 `speed`（`0.25`–`4.0`）。
- **观看历史（`history`）与信息流（`feed`）**：
  - `history` 需已登录态，`limit` 默认 `20`（`1`–`50`），`business` 默认 `all`（可选 `archive`、`pgc`、`live`），通过 `max`、`viewAt`、`cursorBusiness` 游标翻页。
  - `feed` 的 `source` 默认 `recommend`（首页个性化推荐），可选 `following`（关注动态，需已登录态，用 `offset` 游标翻页）与 `popular`（全站热门），`limit` 默认 `15`（`1`–`30`），`page` 默认 `1`（`1`–`50`）。

## 错误码与排障建议

- `400`（`invalid_bilibili`）：检索词为空、`id` 格式非法、`page` 超出总分集数，或 `mpvName` 误传了保留名 `cast`。
- `401`（`bilibili_unauthorized`）：调用 `history` 或 `feed`（`following`）时缺少有效 `SESSDATA` 登录态；引导用户临时打开 `bilibili` Chrome 实例扫码登录即可。
- `403` / `404`（`bilibili_forbidden` / `bilibili_not_found`）：稿件不存在、已下架或存在地区/权限限制。
- `413` / `429`（`bilibili_limit` / `bilibili_rate_limited`）：响应体积超限或触发上游风控限流。
- `502` / `503` / `504`（`bilibili_upstream` / `bilibili_unavailable` / `bilibili_timeout`）：上游异常、本地 `mpv` / Sway 会话不可用或请求超时。
