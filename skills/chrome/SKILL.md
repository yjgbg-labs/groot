---
name: chrome
description: 通过Groot控制持久化Chromium实例、标签页与网页自动化时使用
---

# Chrome 浏览器自动化

当用户要求在服务端启动或管理持久化 Chromium 浏览器配置实例、操控标签页、抓取网页结构化交互快照、模拟点击输入滚动、执行页面上下文脚本、截取网页 PNG 或提取站点 Cookie 时，使用本 skill。普通免渲染 HTTP 抓取优先使用常规网络请求工具。

## 核心约定与安全边界

- 统一通过 Groot 服务端的 `chrome` 命名空间及其子命名空间（`chrome.instance`、`chrome.tab`、`chrome.page`）执行，调用前先按需检索最新工具签名。
- 服务端通过持久化的 CDP（Chrome DevTools Protocol）WebSocket 连接直接托管浏览器进程与命名配置目录，不依赖外部 Puppeteer 或 Playwright 运行时。
- **命名与参数规范**：`instanceName` 与 `tabName` 均须为 `1`–`64` 位 ASCII 字母、数字、点、下划线或连字符，且以字母或数字开头；同一实例内标签页名称唯一（弹窗或人工新建标签页会自动分配名称）。
- 回复与日志摘要中严禁输出通过 `chrome.cookies` 或页面存储读取到的敏感会话 Cookie、`HttpOnly` 令牌或认证凭据明文。

## 配置、运行时与实例生命周期

- **热加载配置（`$GROOT_HOME/application.conf` 的 `chrome` 段）**：
  - `home`：Chrome 数据与托管运行时根目录（留空时默认位于 `$GROOT_HOME/chrome`，含 `runtime/` 与各实例持久化 profile 目录）。
  - `binary`：可选自定义浏览器可执行文件路径；留空时优先使用 `chrome.upgrade` 安装在 `runtime/` 下的 Google Chrome for Testing，其次探测系统浏览器。
  - `display` / `waylandDisplay`：有头或 `kiosk` 模式下可选覆盖的图形显示环境标识。
  - `defaultTimeoutMs`：默认操作超时，默认 `30000` 毫秒（有效范围 `1`–`120000`）。
- **运行时升级（`chrome.upgrade`）**：支持 `channel`（默认 `Stable`，可选 `Beta`、`Dev`、`Canary`）与 `force`（默认 `false`），下载并原子激活 Chrome for Testing。
- **实例启停与清理（`chrome.instance`）**：
  - `start` 启动或复用指定 `instanceName` 的持久化 profile：`headless`（无头模式）与 `kiosk`（全屏窗口）默认均为 `false` 且互斥；有头模式（`headless` 为 `false`）下服务端会自动注入默认窗口类名 `groot-chrome-<instanceName>`（返回于实例的 `windowClass` 字段，可直接供 `sway` 模块按类名定位上下屏）及遮挡窗口后台防渲染节流参数；`extraArgs` 最多支持 `128` 项（总长不超过 `65536` 字符，每项须为 `--flag` 或 `--flag=value`），但 `--user-data-dir`、`--headless`、`--kiosk` 与 `--remote-debugging-*` 由服务端统一托管，禁止在 `extraArgs` 中传入。
  - 实例运行期间若需切换 `headless` / `kiosk` 显示模式或修改 `extraArgs`，必须先调用 `stop` 关闭实例后再重新 `start`（否则返回 `409`）。
  - `stop` 关闭浏览器进程与标签页但完整保留磁盘上的登录态、Cookie 与本地存储；`purge` 会停止实例并永久删除其 profile 目录与元数据，仅在用户明确要求彻底清空时使用。

## 页面快照、元素定位与交互顺序

- **快照引用机制（`chrome.page.snapshot`）**：
  - 返回带层级关系、DOM 类型、点击提示与 `frameId` 的节点树：`maxNodes` 默认 `1000`（范围 `1`–`5000`），`format` 默认 `json`（设为 `text` 时返回更紧凑的纯文本树且 `nodes` 为空），`interactiveOnly` 默认 `false`（开启后仅保留可交互控件，节点上限在过滤后计算）。
  - **每次调用 `snapshot` 都会重新生成并替换该页面的元素 `ref`**：执行导航、点击引发 DOM 重建后，旧 `ref` 失效并触发 `409`（`chrome_stale_ref`），此时必须重新获取一次快照再继续操作。
- **导航与交互（`chrome.page`）**：
  - 所有页面操作统一支持 `timeoutMs`（默认 `30000`，范围 `1`–`120000`）。
  - `goto` 与 `reload` 的 `waitUntil` 默认 `domcontentloaded`（可选 `commit`、`domcontentloaded`、`load`）；支持 `back` 与 `forward` 历史跳转。
  - `click`、`hover`、`input`、`select`、`check`、`scroll`、`wait` 的 `target` 均支持传入最新快照中的 `ref` 或唯一 CSS 选择器（穿透开放 Shadow DOM）；使用 CSS 选择器操作子框架元素时可配合快照返回的 `frameId`。
  - `input` 的 `clear` 默认 `true`（替换原文本，追加输入时设为 `false`）；`scroll` 省略 `target` 时按像素偏移滚动（`deltaX` 默认 `0`、`deltaY` 默认 `600`）；`wait` 的 `state` 默认 `visible`（可选 `visible`、`hidden`、`attached`、`detached`），直到所传元素、可见文本与精确 URL 条件同时满足。
  - `evaluate` 以纯文本请求体接收浏览器主世界 JavaScript 表达式并等待 Promise 完成返回 JSON（浏览器环境内无服务端 `tools.*`，`undefined` 转为 `null`）。
  - `screenshot` 在服务端保存 PNG（`fullPage` 默认 `false`）并返回本地绝对路径与尺寸；`chrome.cookies` 按纯主机名 `domain`（不含协议、端口或路径）读取该域及子域的全部 Cookie。

## 错误码与排障建议

- `400`（`invalid_chrome`）：实例/标签名非法、`headless` 与 `kiosk` 同时开启、`extraArgs` 包含受托管参数或 `domain` 带有协议路径。
- `404`（`chrome_not_found`）：目标实例、标签页或 `frameId` 不存在。
- `409`（`chrome_conflict` / `chrome_stopped` / `chrome_stale_ref`）：实例处于停止状态、同名标签页冲突、未先 `stop` 即变更启动模式，或快照 `ref` 已过期（重新执行 `snapshot` 即可恢复）。
- `413`（`chrome_limit`）：脚本返回值或快照体积超出限制。
- `502` / `503`（`chrome_unavailable`）/ `504`（`chrome_timeout`）：CDP 协议或页面脚本报错、未安装浏览器可执行文件（先执行 `chrome.upgrade`）或图形显示不可用、以及页面加载或等待条件超时。
