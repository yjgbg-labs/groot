---
name: email
description: 通过Resend收发电子邮件、查投递状态、读收件正文附件及配置邮件Webhook时使用
---

# Email（Resend）

当用户要求通过 Resend 发送邮件、回复邮件、查询发信投递状态、读取收到的入站邮件正文与附件，或管理 Resend 域名与 Webhook 时，使用本 skill。涉及 DNS 记录与隧道配置转向 `cloudflare` skill，涉及入站回调托管转向 `webhook` skill，涉及 Telegram 通知转发转向 `telegram` skill。

## 核心约定

- 统一通过 Groot 服务端的 `resend` 命名空间及其子命名空间（`resend.email`、`resend.received`）执行，调用前先按需检索最新工具签名。
- 严禁在回复、脚本源码或日志摘要中输出明文 `apiKey` 或 Webhook 签名密钥。
- Resend 的 `email.received` Webhook 仅推送邮件元信息，不附带完整正文与附件内容；处理入站邮件时须按 `email_id` 再调用 `resend.received.get` 拉取正文，按需调用 `resend.received.attachment` 获取附件下载链接。

## 配置与安全边界

- **热加载配置（`$GROOT_HOME/application.conf` 的 `resend` 段）**：
  - `apiKey`：Resend API 密钥（默认空字符串；留空时调用接口返回 `400 resend_unconfigured`），修改保存后服务自动热重载，无需重启。
  - `defaultFrom`：默认发件人地址（支持中文显示名配 ASCII 邮箱地址的组合格式，邮箱地址本身仅支持 ASCII 字符）。
  - `apiBase`：上游接口地址，默认 `https://api.resend.com`。
  - `timeout`：单次 HTTP 请求超时，默认 `30s`（最小生效值 `1s`）。
- 外部请求统一复用服务端共享的虚拟线程 `HttpClient`，不额外维护本地状态库。

## 关键参数、默认值与约定

- **发送邮件（`resend.send`）**：
  - 必填：`to`（非空收件人列表）、`subject`（非空主题），以及 `text` 与 `html` 至少提供其一。
  - 可选：`from`（省略时自动回退至 `resend.defaultFrom`）、`cc`、`bcc`、`replyTo`、`headers`。
  - 回复已有邮件时，在 `headers` 中传入原邮件的 `In-Reply-To` 与 `References` 以保持对话线程；尽量沿用对方发往的收件地址作为 `from`。
- **发信查询（`resend.email.list` / `resend.email.get`）**：
  - `list` 支持可选 `limit`（范围 `1`–`100`）；`get` 按邮件 `id` 查询投递状态（如 `sent`、`delivered`、`bounced`、`complained`）。
- **收信与附件（`resend.received.list` / `get` / `attachment`）**：
  - `list` 支持可选 `limit`（范围 `1`–`100`）；`get` 返回发件人、收件人、主题、`text`、`html`、`headers`、`message_id`、`authentication`（SPF/DKIM/DMARC 结果）与 `attachments` 列表。
  - `attachment` 接收 `emailId` 与 `attachmentId`，返回附件元数据及带过期时间的 `download_url`。
- **底层接口（`resend.api`）**：
  - 支持 `GET`、`POST`、`PUT`、`PATCH`、`DELETE` 及任意相对路径 `path`、可选 `query` 与 `body`，用于域名管理、验证及 Webhook 管理等低频操作。

## 错误码与排障建议

- `400`（`resend_unconfigured` / `invalid_resend`）：尚未在 `application.conf` 填写 `resend.apiKey`、`from` 与 `defaultFrom` 同时为空、缺少 `text`/`html`，或上游返回 `422` 邮箱格式非法（常见于邮箱地址含非 ASCII 字符或未验证域名）。
- `401`（`resend_auth`）：API Key 无效或权限不足（如仅含发信权限却调用域名或收信接口）。
- `404`（`resend_not_found`）：邮件 ID、附件 ID 或目标资源不存在。
- `429`（`resend_rate_limited`）：触发 Resend 速率或每日/每月免费额度限制。
- `502`（`resend_upstream`）/ `504`（`resend_timeout`）：上游网络异常或超过 `resend.timeout` 截止时间。
