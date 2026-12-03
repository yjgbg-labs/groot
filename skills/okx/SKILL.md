---
name: okx
description: 查询或操作OKX行情、衍生品指标、账户仓位、交易下单、资金划转及实时流时使用
---

# OKX

当用户要求查询 OKX 现货与合约实时行情、K 线、盘口深度、资金费率、持仓量、全网爆仓单，或管理统一交易账户余额、全账户资产估值、合约仓位、杠杆、现货与策略委托单、内部资金划转及公共实时数据流时，使用本 skill。

## 核心约定与安全边界

- 统一通过 Groot 服务端的 `okx` 命名空间及其子命名空间（`okx.profile`、`okx.market`、`okx.public`、`okx.account`、`okx.trade`、`okx.asset`）执行，调用前先按需检索最新工具签名。
- **OAuth 设备码鉴权与能力边界**：私有接口统一采用 OKX OAuth 2.0 设备码授权（默认 `scope` 为 `live:read live:trade`），**不支持链上提币接口，也不支持私有 WebSocket 频道**（订单与仓位变动统一通过 `okx.trade.*` 与 `okx.account.*` 轮询获取）。
- **无默认账号，强制显式 `profile`**：服务端不维护隐式默认账号；所有涉及登录凭证的操作（`login`、`logout`、`whoami`、`okx.account.*`、`okx.trade.*`、`okx.asset.*` 以及 `auth` 为 `true` 的 `okx.api`）**必须每次显式传入目标 `profile` 名称**，未知已存账号时先调用 `okx.profile.list` 查询。
- 公共行情（`okx.market`）、衍生品公共指标（`okx.public`）及实时流（`okx.stream`、`okx.watch`）免鉴权直接可用，不接收 `profile` 参数。
- 回复与日志摘要中严禁输出明文 `accessToken`、`refreshToken`、`clientSecret` 或状态文件原始凭证。

## 配置与 OAuth 凭证管理

- **热加载配置（`$GROOT_HOME/application.conf` 的 `okx` 段）**：
  - `apiBase`：默认 `https://www.okx.com`（支持环境变量 `OKX_API_BASE` 覆盖，可按账户注册区域切换 `https://eea.okx.com` 或 `https://us.okx.com`）。
  - `wsPublicUrl` / `wsBusinessUrl`：实盘公共 WebSocket 地址，默认分别为 `wss://ws.okx.com:8443/ws/v5/public` 与 `wss://ws.okx.com:8443/ws/v5/business`（支持环境变量 `OKX_WS_PUBLIC_URL`、`OKX_WS_BUSINESS_URL`）。
  - `wsSimulatedPublicUrl` / `wsSimulatedBusinessUrl`：模拟盘公共 WebSocket 地址，默认指向 `wss://wspap.okx.com:8443/ws/v5/*?brokerId=9999`。
  - `proxyUrl`：可选 HTTP/HTTPS 代理地址，默认空字符串直连（支持环境变量 `OKX_PROXY_URL` 覆盖）。
  - `timeout`：单次请求超时，默认 `30s`。
  - `maxJsonBytes`：响应与单帧体积上限，默认 `4 MiB`（范围 `1 KiB`–`64 MiB`）。
  - `maxRateLimitWaitMs`：幂等 `GET` 请求遇到 `429` 或上游 `50011` 限流时的退避等待上限，默认 `15000` 毫秒（范围 `0`–`120000`，最多重试 `2` 次）。
  - `tradePolicy`：交易风控策略，默认 `live`（可选 `live`、`simulated-only`、`readonly`，支持环境变量 `OKX_TRADE_POLICY`）。
- **设备码登录与自动续期（`$GROOT_HOME/okx/state.json`，权限 `0600`）**：
  - 登录与退出接口仅对终端客户端开放，不对 Code Mode 与 GraalJS 暴露：终端调用 `login` 并指定 `profile`（`1`–`64` 位字母、数字、下划线或连字符，模拟盘可将 `simulated` 设为 `true`）后，服务端自动完成客户端注册并以 `SSE` 流实时输出一次性设备码与浏览器授权链接，用户在浏览器确认后自动验活落盘。
  - 访问私有接口时，若 `accessToken` 距离过期不足 `300` 秒，服务端自动使用 `refreshToken` 静默换新并原子回写状态文件；遇到刷新失效返回 `401` 时提示用户在终端重新执行 `login`。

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
- **资金估值与内部划转**：
  - `asset.valuation` 默认按 `USD` 汇总资金账户、交易账户与赚币账户资产估值。
  - `asset.transfer` 的 `from` 与 `to` 支持直接传语义名 `funding`（对应编码 `6`）与 `trading`（对应编码 `18`），默认从 `funding` 划转至 `trading`。
- **公共实时流与长尾接口**：
  - 终端持续盯盘使用 `okx.stream`（输出 `SSE` 事件流）；Code Mode 与 GraalJS 采样实时推送使用 `okx.watch`（`maxEvents` 默认 `5`、范围 `1`–`200`，`duration` 默认 `5s`、上限 `60s`）。
  - `scope` 默认 `auto`，自动将 `candle*`、`trades-all`、`sprd-*` 路由至公共 `business` 流，其余公共频道（如 `tickers`、`books5`、`trades`、`funding-rate`、`liquidation-orders`）路由至 `public` 流，每 `20s` 自动发送心跳保活。
  - 网格机器人、赚币理财、期权指标等其余非提币类 v5 接口统一通过 `okx.api` 调用（`auth` 为 `true` 时必须显式传入 `profile`）。

## 错误码与排障建议

- `400`（`invalid_okx`）：参数非法、私有操作漏传 `profile`、尝试调用不支持的私有流或提币路径、`baseSz` 折算张数不满足 `minSz`/`lotSz` 步进，或上游业务拒单（如 `51008` 余额/保证金不足）。
- `401`（`okx_unauthenticated`）：指定的 `profile` 不存在，或 OAuth 令牌已过期/撤销且无法刷新，提示用户在终端重新登录该 `profile`。
- `403`（`okx_forbidden`）：浏览器拒绝设备码授权、触发本地 `tradePolicy` 拦截，或账户所在司法辖区/站点域名不匹配（如 `51155`、`51734`，需调整 `apiBase`）。
- `404`（`okx_not_found`）：交易对或订单（`51603`）不存在。
- `409`（`okx_conflict`）：重复的 `clOrdId` 或 `clientId`（`51016`）。
- `413`（`okx_limit`）/ `429`（`okx_rate_limited`）：响应超出 `maxJsonBytes` 上限，或触发 OKX 速率限制（`50011`）。
- `502`（`okx_upstream`）/ `504`（`okx_timeout`）：OKX 上游服务异常、代理不可达，或设备码超时未完成浏览器确认。
