---
name: vod
description: 配置、探测或同步苹果CMS公共影视采集源原始片库与分类时使用
---

# 影视采集源同步模块

当用户要求配置苹果CMS（MacCMS）公共影视采集源、检测采集接口连通性、查看已同步的原始分类树与片库统计、或执行防限流的增量与历史回填同步时，使用本 skill。周期性触发同步任务归属 `schedule` skill，直接对底层受管数据库执行自定义查询归属 `sqlite` skill。

## 核心架构与职责边界

- 统一通过 Groot 服务端的 `vod` 命名空间（`status`、`probe`、`categories`、`sync`）执行，调用前先按需检索最新工具签名。
- **配置驱动源清单**：采集源名称与接口地址统一声明在 `$GROOT_HOME/application.conf` 的 `vod.sources` 列表中（支持热加载）。数据库以源的 `name` 作为联合主键标识，当上游更换防封接口域名时，仅更新 `apiUrl` 并保留原 `name` 即可无缝继承已入库记录与同步游标。
- **受管 SQLite 存储复用**：模块在首次读写时自动在 `sqlite` 模块中查找或创建名为 `sqliteEnv`（默认 `vod`）的受管数据库，开启 `WAL` 日志模式并维护 `raw_categories`、`raw_videos` 与 `sync_cursors` 三张表，不产生散落的状态文件。
- **礼貌限速与会话隔离**：
  - 跨源并发、单源绝对串行：服务端按源名维护独立的互斥同步锁、翻页限流计时器与内存会话 Cookie（自动保持 `PHPSESSID`），并开启 `gzip` / `deflate` 解压。
  - 自动清洗三级分隔符播放串：开启 `storePlayM3u8` 时仅保留 `.m3u8` 播放组并剥离网页分享组与下载组，同时压缩原始 `meta_json` 中的空白占位字段。

## 关键参数、默认值与配置边界

- **热加载配置（`$GROOT_HOME/application.conf` 的 `vod` 段）**：
  - `sqliteEnv`：绑定的受管 SQLite 环境名，默认 `vod`。
  - `minIntervalMs` / `jitterMs`：单源翻页最小间隔（默认 `700` 毫秒）与附加随机抖动上限（默认 `500` 毫秒），取值范围均为 `0`–`60000`。
  - `retryBaseDelayMs`：遇到 `429`、`5xx` 或网络抖动时的退避基础等待时长，默认 `3000` 毫秒（范围 `0`–`60000`，按 `3` 倍指数退避最多尝试 `3` 次后熔断该源本轮同步）。
  - `timeout` / `maxResponseBytes`：单页请求超时默认 `20s`；解压后单页响应体上限默认 `16777216` 字节（`16 MiB`，范围 `65536`–`67108864`），兼容数千期长篇综艺详情页。
  - `defaultMaxPages` / `defaultIncrementalHours`：单次步进每源默认最大拉取页数 `50`（范围 `1`–`500`），增量同步默认回看窗口 `6` 小时（范围 `1`–`168`）。
  - `storePlayM3u8`：是否在 `raw_videos` 中保留清洗后的 `.m3u8` 剧集串，默认 `true`。
  - `sources`：采集源对象数组（默认空数组），每项包含非空唯一名称 `name`、合法 HTTP/HTTPS 地址 `apiUrl` 及可选开关 `enabled`（默认 `true`）。
- **有界步进同步（`sync`）**：
  - `mode` 默认 `auto`（可选 `auto`、`incremental`、`backfill`、`categories`）：在 `auto` 下先按 `24` 小时周期刷新分类字典并初始化总页数，再优先拉取最近 `hours` 小时的新增更新（遇到整页早于既有 `lastVodTime` 水位时提前截断），最后消耗剩余 `maxPages` 配额从 `backfillPage` 向第 `1` 页倒序回填历史片库（每 `5` 页原子提交一次游标，回填至 `0` 表示全量完成）。
  - 省略 `source` 时并发同步全部 `enabled` 为 `true` 的源（正在同步中的源自动标记为 `busy` 跳过）；显式指定单个正在运行中的 `source` 时返回 `409`。

## 错误码与排障建议

- `400`（`invalid_vod`）：页数或小时窗口越界，或源接口 URL 格式非法。
- `404`（`vod_not_found`）：指定的 `source` 名称未在 `vod.sources` 配置中声明。
- `409`（`vod_conflict`）：目标单源已有同步任务正在执行。
- `413`（`vod_limit`）：上游单页解压体积超过 `maxResponseBytes`。
- `429` / `502` / `503` / `504`（`vod_rate_limited` / `vod_upstream` / `vod_unavailable` / `vod_timeout`）：上游触发频率限制、返回异常报文、本地存储不可用或请求超时，可先通过 `status` 查看 `lastError` 再用 `probe` 验证连通性。
