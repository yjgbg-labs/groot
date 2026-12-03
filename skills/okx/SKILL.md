---
name: okx
description: 查询或操作OKX行情、衍生品指标、账户仓位、交易下单、资金提充及实时流时使用
---

# OKX

当用户要求查询 OKX 现货与合约实时行情、K 线、盘口深度、资金费率、持仓量、全网爆仓单，或管理统一交易账户余额、合约仓位、杠杆、现货与策略委托单、资金划转、充币地址、链上/内部提币及实时数据流时，使用本 skill。

## 核心约定与安全边界

- 统一通过 Groot 服务端的 `okx` 命名空间及其子命名空间（`okx.profile`、`okx.market`、`okx.public`、`okx.account`、`okx.trade`、`okx.asset`）执行，调用前先按需检索最新工具签名。
- **无默认账号，强制显式 `profile`**：服务端不维护任何隐式激活账号；所有涉及私有凭证的操作（含 `login`、`logout`、`whoami`、`okx.account.*`、`okx.trade.*`、`okx.asset.*`、`auth` 为 `true` 的 `okx.api`，以及订阅私有频道的 `okx.stream` / `okx.watch`）**必须每次显式传入目标 `profile` 名称**，未知当前有哪些配置时先调用 `okx.profile.list` 查看，严禁猜测账号名。
- 公共行情（`okx.market`）与衍生品公共数据（`okx.public`）免鉴权直接可用，不接收 `profile` 参数。
- 回复与日志摘要中严禁输出明文 `secretKey`、`passphrase` 或状态文件中的原始凭证内容。

## 配置与凭证持久化

- **热加载配置（`$GROOT_HOME/application.conf` 的 `okx` 段）**：
  - `apiBase`：默认 `https://www.okx.com`（支持环境变量 `OKX_API_BASE` 覆盖，可切换 `https://eea.okx.com` 或 `https://us.okx.com`）。
  - `wsPublicUrl` / `wsPrivateUrl` / `wsBusinessUrl`：实盘 WebSocket 地址，默认分别为 `wss://ws.okx.com:8443/ws/v5/public`、`wss://ws.okx.com:8443/ws/v5/private`、`wss://ws.okx.com:8443/ws/v5/business`（支持环境变量 `OKX_WS_PUBLIC_URL`、`OKX_WS_PRIVATE_URL`、`OKX_WS_BUSINESS_URL`）。
  - `wsSimulatedPublicUrl` / `wsSimulatedPrivateUrl` / `wsSimulatedBusinessUrl`：模拟盘 WebSocket 地址，默认指向 `wss://wspap.okx.com:8443/ws/v5/*?brokerId=9999`。
  - `proxyUrl`：可选 HTTP/HTTPS 代理地址，默认空字符串直连（支持环境变量 `OKX_PROXY_URL` 覆盖）。
  - `timeout`：单次请求超时，默认 `30s`。
  - `maxJsonBytes`：响应与单帧体积上限，默认 `4 MiB`（范围 `1 KiB`–`64 MiB`）。
  - `maxRateLimitWaitMs`：幂等 `GET` 请求遇到 `429` 或上游 `50011` 限流时的退避等待上限，默认 `15000` 毫秒（范围 `0`–`120000`，最多重试 `2` 次）。
  - `tradePolicy`：交易风控策略，默认 `live`（可选 `live`、`simulated-only`、`readonly`，支持环境变量 `OKX_TRADE_POLICY`）。
  - `allowWithdrawal`：是否允许发起或撤销提币，默认 `true`。
- **凭证持久化（`$GROOT_HOME/okx/state.json`，权限 `0600`）**：
  - API 三元组（`apiKey`、`secretKey`、`passphrase`）与显式命名的 `profile`（`1`–`64` 位字母、数字、下划线或连字符）仅通过终端专用的 `login` 接口校验并原子落盘，退出通过终端专用的 `logout` 按显式 `profile` 移除；这两个接口不对 Code Mode 与 GraalJS 暴露。
  - 模拟盘账号登录时将 `simulated` 设为 `true`（服务端按所选 `profile` 自动注入 `x-simulated-trading: 1` 请求头并路由模拟盘流地址）。

## 关键参数、单位换算与实时流约定

- **行情与衍生品查询**：
  - `instType` 取值固定为 `SPOT`、`MARGIN`、`SWAP`、`FUTURES`、`OPTION`。
  - `market.tickers` 默认 `instType` 为 `SPOT`、`sortBy` 为 `volCcy24h`（可选 `volCcy24h`、`change24hPct`、`change24hAsc`、`last`）、`limit` 默认 `50`（范围 `1`–`500`）。
  - `market.candles` 的 `bar` 默认 `1H`，常规上限 `300` 根；将 `history` 设为 `true` 时查询历史归档接口（上限 `100` 根）。
  - `public.fundingRate` 支持传入 `BTC-USDT` 或 `BTC-USDT-SWAP`（自动补齐 `-SWAP`），`historyLimit` 大于 `0`（上限 `100`）时并发拉取近期已结算费率。
- **交易下单与张数换算防呆**：
  - 所有价格与数量字段均采用精确十进制字符串传递，避免浮点精度丢失。
  - **合约张数与币数区分**：OKX 现货的 `sz` 为币数量，而 `SWAP`/`FUTURES`/`OPTION` 的原生 `sz` 为**合约张数**（面值由 `public.instruments` 的 `ctVal` 决定）。调用 `trade.order` 时，可在原生 `sz` 与标的币数量 `baseSz` 中二选一：传入 `baseSz` 时服务端自动查询并缓存 `ctVal`、`lotSz`、`minSz`（缓存有效期 `1h`）完成张数折算与步进整除校验。
  - `tdMode` 在现货省略时默认取 `cash`；合约或杠杆下单必须显式指定 `cross` 或 `isolated`。
  - `trade.order` 支持直接传入 `tpTriggerPx`、`tpOrdPx`、`slTriggerPx`、`slOrdPx` 附带止盈止损（委托价省略时默认 `-1` 市价触发）；独立条件单、OCO、移动止盈止损与时间加权委托使用 `trade.algoOrder`。
- **资金划转与链上/内部提币**：
  - `asset.transfer` 的 `from` 与 `to` 支持直接传语义名 `funding`（对应编码 `6`）与 `trading`（对应编码 `18`），默认从 `funding` 划转至 `trading`。
  - 发起 `asset.withdraw` 前，若不确定网络名称或最小提币额与手续费区间，先调用 `asset.currencies` 核对精确的 `chain`（如 `USDT-TRC20`、`BTC-Bitcoin`）、`minWd` 与 `minFee`。
  - `asset.withdraw` 的 `dest` 默认 `on_chain`（编码 `4`，需地址已在账户白名单中），内部免手续费转账传 `internal`（编码 `3`）。
- **实时流与长尾接口**：
  - 终端持续订阅使用 `okx.stream`（输出 `SSE` 事件流）；Code Mode 与 GraalJS 采样实时推送使用 `okx.watch`（`maxEvents` 默认 `5`、范围 `1`–`200`，`duration` 默认 `5s`、上限 `60s`）。
  - `scope` 默认 `auto`，服务端自动将 `account`、`positions`、`orders` 等路由至私有流（此时必须显式提供 `profile`）并完成签名登录，将 `candle*`、`orders-algo` 等路由至 `business` 流，每 `20s` 自动发送心跳保活。
  - 网格机器人、赚币质押、大宗交易、价差交易等其余 v5 接口统一通过 `okx.api` 调用（`auth` 为 `true` 时必须显式传入 `profile`，`auth` 为 `false` 时不得传 `profile`）。

## 错误码与排障建议

- `400`（`invalid_okx`）：参数非法、私有操作漏传 `profile`、`baseSz` 折算张数不满足 `minSz`/`lotSz` 步进，或上游业务拒单（如 `51008` 可用余额/保证金不足）。
- `401`（`okx_unauthenticated`）：指定的 `profile` 不存在、API Key/Passphrase/签名校验失败，或本机时钟偏移超限（遇到 `50112` 时服务端会自动校准时间偏移）。
- `403`（`okx_forbidden`）：触发本地 `tradePolicy` / `allowWithdrawal` 拦截、当前服务器出口 IP 未加入 OKX API Key 白名单（`50110`），或 API Key 缺少交易/提币权限（`50120`）。
- `404`（`okx_not_found`）：交易对或订单（`51603`）不存在。
- `409`（`okx_conflict`）：重复的 `clOrdId` 或 `clientId`（`51016`）。
- `413`（`okx_limit`）/ `429`（`okx_rate_limited`）：响应超出 `maxJsonBytes` 上限，或触发 OKX 速率限制（`50011`）。
- `502`（`okx_upstream`）/ `504`（`okx_timeout`）：OKX 上游服务繁忙、网络/代理不可达或请求超时。
