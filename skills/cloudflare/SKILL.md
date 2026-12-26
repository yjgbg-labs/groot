---
name: cloudflare
description: 查询或操作Cloudflare账号、域名、DNS、Worker、Pages与D1时使用
---

# Cloudflare

当用户要求查看、配置、部署或清理 Cloudflare 账号下的站点（Zone）、DNS 解析记录、边缘缓存、Workers 脚本与自定义域、Secret 环境变量、Pages 静态站点项目、D1 数据库，或调用底层 v4 REST 与 GraphQL 分析接口时，使用本 skill。

## 核心约定

- 统一通过 Groot 服务端的 `cloudflare` 命名空间及其子命名空间（`cloudflare.account`、`cloudflare.zone`、`cloudflare.dns`、`cloudflare.worker`、`cloudflare.pages`、`cloudflare.d1`）执行，调用前先按需检索最新工具签名。
- 路由器本地 Mihomo 静态域名解析归属 `dns` skill；公网权威域名解析、CDN 代理开关、边缘缓存清理与无服务器资源管理归属本 skill。
- 回复与日志摘要中严禁输出任何明文 API Token、Worker Secret 文本或状态文件中的敏感凭证。

## 配置、凭证与上下文边界

- **热加载传输配置（`$GROOT_HOME/application.conf` 的 `cloudflare` 段）**：
  - `apiBase`：默认 `https://api.cloudflare.com/client/v4`。
  - `timeout`：单次请求超时，默认 `30s`（Multipart 上传至少保留 `60s`）。
  - `maxJsonBytes` / `maxUploadBytes`：JSON 响应上限默认 `4 MiB`（范围 `1 KiB`–`64 MiB`），Worker 上传体积上限默认 `32 MiB`（范围 `1 KiB`–`64 MiB`）。
  - `maxRateLimitWaitMs`：遇到上游 `429` 且返回 `Retry-After` 不超过该阈值时自动退避重试（默认 `30000` 毫秒，最多重试 `2` 次）。
- **凭证与默认上下文持久化（KV 键 `cloudflare:state`，落盘于 `$GROOT_HOME/kv.jsonl`，权限 `0600`）**：
  - API Token 统一通过终端专用的 `login` 接口校验（兼容 User API Token 与 Account API Token）并原子落盘，退出通过终端专用的 `logout` 清除；这两个接口不对 Code Mode 与 GraalJS 暴露。
  - 当可见账号或站点仅有唯一一项时，服务端自动将其记录为 `defaultAccountId` 与 `defaultZoneId`；多账号场景可通过 `account.use` 切换默认目标。
  - 遇到 `401`（`cloudflare_unauthenticated`）时，停止重试并提示用户在终端完成登录。

## 关键参数、默认值与限制

- **账号与站点自动推导**：
  - 所有账号级操作均可省略 `accountId`，默认读取 `defaultAccountId`。
  - 所有站点与 DNS 操作均可省略 `zone`（支持传入域名或 32 位十六进制 `zoneId`）；操作具体主机名记录时，服务端优先按最长域名后缀自动匹配所属站点，其次回退 `defaultZoneId`。
- **DNS 解析与缓存管理**：
  - `dns.upsert`、`dns.create`、`dns.update` 的 `name` 支持传入 `@`、相对子域前缀或完整域名，服务端自动补齐站点后缀；开启 `proxied` 为 `true` 时 `ttl` 自动固定为 `1`（未代理时有效范围 `60`–`86400` 秒）。
  - 单域名单类型幂等同步优先使用 `dns.upsert`；同名多值记录（如多条 `TXT`、`MX` 或轮询 `A` 记录）使用 `dns.create` 并按 `recordId` 执行 `dns.update` 或 `dns.delete`。
  - `zone.purgeCache` 必须二选一：将 `purgeEverything` 设为 `true`，或至少提供 `files`、`hosts`、`prefixes`、`tags` 之一。
- **Workers 部署与清理**：
  - `worker.deploy` 要求在 `code`（内联 ES Module 源码）与 `scriptPath`（本地脚本文件路径）中二选一，`mainModule` 默认 `worker.js`，`compatibilityDate` 默认 `2026-04-01`，`observability` 默认 `true`。
  - 更新已有 Worker 代码且希望保留线上既有数据库或密钥绑定时，将 `keepBindings` 设为 `true`；需要直接挂载子域入口时传入 `customDomains` 列表。
  - `worker.delete` 的 `cleanRoutesAndDomains` 默认 `true`，删除脚本前会自动解绑其自定义域、关联路由及非只读的 `100::` 占位解析，防止遗留悬空路由。
- **Pages 静态站点部署与清理（`cloudflare.pages`）**：
  - `pages.deploy` 接收目标项目名 `project` 与服务端本地静态产物目录 `directory`（及可选 `branch`、`commitMessage`、`customDomains`、`accountId`），采用增量 BLAKE3 Direct Upload 上传变更文件；项目不存在时自动创建，传入 `customDomains` 时自动绑定自定义域名并同步配置开启代理的 CNAME 解析记录。
  - `pages.list` 与 `pages.get` 查看项目列表、关联域名及近期部署状态；`pages.delete` 的 `cleanDomains` 默认 `true`，删除项目前自动解绑其自定义域名并清理对应 CNAME 记录。
- **D1 查询与底层逃逸舱**：
  - `d1.query` 的 `database` 支持直接传入数据库名称或 UUID，参数化绑定值通过 `params` 数组传递。
  - R2、KV、Tunnel、Rulesets 等其余未单独封装的 v4 接口统一调用 `cloudflare.api`：`path` 支持 `{account_id}` 与 `{zone_id}` 占位符自动替换，`unwrapResult` 默认 `true`，`GET` 列表接口可将 `paginate` 设为 `true`（`maxPages` 默认 `10`、上限 `50`）。
  - 流量、请求量与计费统计使用 `cloudflare.graphql`。

## 错误码与排障建议

- `400`（`invalid_cloudflare`）：参数格式非法、本地静态目录不可读，或多账号/多站点场景下无法自动推导目标，需显式传入 `accountId` 或 `zone`。
- `401`（`cloudflare_unauthenticated`）/ `403`（`cloudflare_forbidden`）：未登录、Token 已失效，或当前 API Token 缺少对应资源权限，核查报错中的上游错误码并在控制台补充权限。
- `404`（`cloudflare_not_found`）：目标站点、DNS 记录、Worker、Pages 项目或 D1 数据库不存在。
- `409`（`cloudflare_conflict`）：存在重复记录或同名多条记录导致无法唯一定位，改用显式 `recordId` 操作。
- `413`（`cloudflare_limit`）/ `429`（`cloudflare_rate_limited`）：脚本或响应超过体积限制，或触发速率限制。
