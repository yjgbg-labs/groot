---
name: bilibili
description: 搜索B站视频番剧、查询分P元信息、读取观看历史与推荐动态时使用
---

# Bilibili 搜索、详情与动态查询

当用户需要搜索 B 站视频、番剧或电影电视剧，查询指定 `BV` / `av` / `ss` / `ep` 的完整元信息、多 P 分集列表与观看进度，或读取个人观看历史、首页个性化推荐、关注 UP 主更新动态与全站热门榜单时，使用本 skill。拿到目标 `playUrl` 后的本地硬解播放与进度音量控制归属 `mpv` skill，电视窗口上屏与分屏编排归属 `sway` skill，扫码登录或网页交互归属 `chrome` 实例。

## 核心模型与免进程 Cookie 复用

- 统一通过 Groot 服务端的 `bilibili` 命名空间（`search`、`video`、`history`、`feed`）执行，调用前按需检索最新工具签名。
- **零 Chrome 进程开销**：服务端直接以临时快照只读方式解析受管 Chrome 实例（默认 `bilibili`）落盘的 Chromium SQLite Cookie 库（自动解密 Linux `v10` 对称加密并兼容 `meta` 版本 `24+` 域名摘要前缀），无需启动任何浏览器进程即可携带大会员登录态访问 B 站接口，且按文件修改时间自动缓存与热刷新。
- **自动 WBI 签名与过期重签**：服务端自动从 `/x/web-interface/nav` 提取并缓存 WBI 密钥（默认缓存 `6h`），遇到上游签名失效时自动单次刷新重试。
- **与 `mpv` 无缝衔接**：所有结果条目与分集均返回标准化 `playUrl`（以及以秒为单位的 `progressSec` 历史进度）；直接将 `playUrl`（及可选 `startSec`）交给 `mpv` 模块的 `play` 接口即可，服务端会自动为 B 站域名挂载同一份 Chrome Profile Cookie 以解锁 `4K` / 大会员画质并启用网络断流重连。
- **安全红线**：严禁在回复、日志或中间输出中打印 `SESSDATA`、`bili_jct` 等任何 Cookie 明文。

## 关键参数、默认值与配置边界

- **热加载配置（`$GROOT_HOME/application.conf` 的 `bilibili` 段）**：
  - `apiBaseUrl`：上游接口地址，默认 `https://api.bilibili.com`。
  - `chromeInstance`：提供登录 Cookie 的受管 Chrome 实例名，默认 `bilibili`（默认解析 `$GROOT_HOME/chrome/instances/bilibili/profile/Default/Cookies`）；也可通过 `cookiesDbPath` 显式指定 Cookie 库路径。
  - `timeout` / `wbiCacheTtl` / `maxResponseBytes`：单次请求超时默认 `20s`，WBI 签名密钥缓存默认 `6h`，单次解压响应上限默认 `4 MiB`（范围 `4 KiB`–`32 MiB`）。
- **搜索（`search`）**：
  - `keyword` 为必填检索词（`1`–`128` 字符）；标题会自动剥离上游高亮 HTML 标签并还原转义字符。
  - `kind` 默认 `video`（UP 主投稿视频），查番剧动漫传 `bangumi`，查电影、纪录片或电视剧传 `media`。
  - `order` 在 `kind` 为 `video` 时生效，默认 `totalrank`（综合），可选 `click`（最多播放）、`pubdate`（最新发布）、`dm`（最多弹幕）、`stow`（最多收藏）。
  - `page` 默认 `1`（范围 `1`–`50`），`limit` 默认 `15`（范围 `1`–`50`）。
- **视频与番剧影视详情（`video`）**：
  - `id` 支持直接传入 `BV` 号、`av` 号、纯数字 `aid`、番剧季号 `ss`、单集号 `ep`、完整的 `bilibili.com` 视频或番剧链接，以及 `b23.tv` 短链。
  - 返回总时长、UP 主或出品信息、计数评分、主 `playUrl`、账号已看秒数 `progressSec` 与对应分集号 `lastPlayPage`，以及完整的 `pages` 分 P / 剧集列表（每集均含独立 `playUrl`、`cid` 与秒级 `durationSec`）。
- **观看历史（`history`）**：
  - 需已登录态；`limit` 默认 `20`（范围 `1`–`50`），`business` 默认 `all`（可选 `archive`、`pgc`、`live`）。
  - 返回条目含已观看秒数 `progressSec`、是否看完 `finished` 及精确到对应分集或 `ep` 的 `playUrl`；翻页时将上一页 `nextCursor` 的 `max`、`viewAt`、`business` 分别传入对应游标参数。
- **推荐、关注动态与热门流（`feed`）**：
  - `source` 默认 `recommend`（首页个性化推荐），可选 `following`（关注 UP 主与追番最新视频动态，需已登录态）和 `popular`（全站热门视频）。
  - `limit` 默认 `15`（范围 `1`–`30`），`page` 默认 `1`（范围 `1`–`50`）；`following` 动态流翻页时将上一页返回的 `nextOffset` 传入 `offset`。

## 错误码与排障建议

- `400`（`invalid_bilibili`）：检索词为空，或 `id` 不是合法的 `BV` / `av` / `ss` / `ep` 标识或 B 站链接。
- `401`（`bilibili_unauthorized`）：调用 `history`、`feed`（`following`）时未检测到 `SESSDATA` 登录 Cookie 或登录态已失效；引导用户临时打开 `bilibili` Chrome 实例完成一次扫码登录即可。
- `403` / `404`（`bilibili_forbidden` / `bilibili_not_found`）：稿件不存在、已下架或存在地区/权限限制。
- `413` / `429`（`bilibili_limit` / `bilibili_rate_limited`）：响应体积超限或触发上游风控限流（停止高频并发重试）。
- `502` / `504`（`bilibili_upstream` / `bilibili_timeout`）：B 站上游接口异常或网络超时。
