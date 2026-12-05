---
name: mijia
description: 查询或控制米家智能家居设备、多成员体脂秤及小米运动健康穿戴指标时使用
---

# 米家与运动健康

当用户要求查询或控制米家（Xiaomi IoT）家庭设备、读取多成员体脂秤身体成分记录，或查询小米手表与穿戴设备的心率、血氧、睡眠、压力、步数及运动记录时，使用本 skill。

## 核心约定与安全边界

- 统一通过 Groot 服务端的 `mijia` 命名空间及其子命名空间（`mijia.home`、`mijia.device`、`mijia.scale`、`mijia.health`）执行，调用前先按需检索最新工具签名。
- **单账号双域会话与静默续期**：
  - 服务端维护单个小米账号会话状态（持久化于 `$GROOT_HOME/mijia/state.json`，文件权限固定为 `0600`），同时涵盖米家物联网域（`xiaomiio`）与小米运动健康域（`miothealth`）。
  - 登录与登出接口（`login`、`loginToken`、`logout`）仅对终端开放，不对 Code Mode 与 GraalJS 暴露。终端执行扫码登录时通过 `SSE` 流直接输出紧凑字符二维码与备用链接，米家客户端确认后自动完成双域换票落盘。
  - 运行期任一域返回 `401` 或业务鉴权过期码 `2` 时，服务端在互斥锁内自动利用 `passToken` 静默刷新对应域的 `serviceToken` 与 `ssecurity` 并重放请求；仅当 `passToken` 彻底过期失效时才提示用户在终端重新扫码登录。
- **凭证脱敏与控制风控**：
  - `whoami`、`device.list` 以及默认参数下的 `device.get` 绝不返回明文 `passToken`、`serviceToken`、`ssecurity`、局域网 `token` 或蓝牙 `beaconkey`；仅在用户明确需要本地直连解密且将 `includeCredentials` 设为 `true` 时，才通过 `device.get` 按需提取设备级密钥。
  - 回复与日志摘要中严禁输出上述任何明文密钥或状态文件原始内容。
  - 物理设备写操作（`device.setProps` 与 `device.action`）受配置项 `controlPolicy` 约束；对空调、插座、电饭煲等真实家电执行状态变更前，须确认目标设备名称与参数无误。

## 配置项约定

`$GROOT_HOME/application.conf` 的 `mijia` 段支持热加载，全部具备默认值：

- `accountBase`：默认 `https://account.xiaomi.com`（环境变量 `MIJIA_ACCOUNT_BASE`）。
- `iotBase`：默认 `https://api.io.mi.com/app`（环境变量 `MIJIA_IOT_BASE`，非 `cn` 区域自动添加区域子域名前缀）。
- `healthBase`：默认 `https://hlth.io.mi.com`（环境变量 `MIJIA_HEALTH_BASE`，非 `cn` 区域自动添加区域子域名前缀）。
- `specBase`：默认 `https://miot-spec.org`（环境变量 `MIJIA_SPEC_BASE`）。
- `defaultRegion`：默认 `cn`，可选 `cn`、`de`、`us`、`sg`、`ru`、`i2`（环境变量 `MIJIA_DEFAULT_REGION`）。
- `controlPolicy`：默认 `allow`，设为 `readonly` 时在服务端拒绝一切属性写入与动作下发（环境变量 `MIJIA_CONTROL_POLICY`）。
- `proxyUrl`：可选代理地址，默认空字符串直连（环境变量 `MIJIA_PROXY_URL`）。
- `timeout`：单次请求超时，默认 `25s`。
- `maxJsonBytes`：上游响应体积上限，默认 `4 MiB`（范围 `1 KiB`–`64 MiB`）。

## 各子域关键参数与执行顺序

- **家庭设备发现与 MIoT 控制（`mijia.home` / `mijia.device`）**：
  - 先通过 `device.list`（支持 `homeId`、`room`、`model`、`onlineOnly`、`keyword` 过滤）定位目标设备的 `did` 或精确名称；`device.get`、`device.spec`、`device.getProps`、`device.setProps`、`device.action` 均支持传入 `did` 或精确设备名称。
  - 未知属性与动作坐标时，先调用 `device.spec` 拉取并缓存设备的 `MIoT-Spec-v2` 服务定义，核对 `siid`、`piid`、`aiid`、读写权限 `access` 及允许的值域范围，切勿盲猜编号。
  - `device.getProps` 支持顶层 `did` 搭配字符串简写数组 `props`（格式如服务与属性点分编号），单次最多批量读取或写入 `50` 项属性。
- **多成员体脂秤（`mijia.scale`）**：
  - 米家体脂秤支持主账号与无独立小米号的家庭子成员并存。先调用 `scale.members` 查看所有成员的 `name`、`accountId`、身高与最近称重时间。
  - 日常速查使用 `scale.latest`（`onlyWithBodyFat` 默认 `true`，优先返回每位成员最近一次包含完整生物电阻抗体脂指标的记录）；拉取历史趋势使用 `scale.records`（`limit` 默认 `20`、上限 `200`，支持按成员 `user` 姓名或 `accountId` 筛选）。
- **穿戴设备与运动健康（`mijia.health`）**：
  - 手表或手环新测得的数据须先经手机端「小米运动健康」同步上云后方可查询；多设备共存时可通过 `sid`（即穿戴设备的 `did`）精确过滤数据来源。
  - `health.latest` 默认一次汇总 `heart_rate`、`single_heart_rate`、`resting_heart_rate`、`spo2`、`stress`、`sleep`、`steps`、`calories` 的最新记录（`perKeyLimit` 默认 `5`、范围 `1`–`50`）。
  - `health.series` 查询单项原始时间序列（`days` 默认 `7`、上限 `365`，`limit` 默认 `100`、上限 `500`）；服务端内部已自动将上游起始窗口提前 `24` 小时并在解密后精确裁剪回目标区间，调用方无需手工补偿小米健康云的 `2` 小时首桶丢失缺陷。
  - 睡眠得分、心率区间、血氧高低值与压力分档等日汇总优先调用 `health.daily`（默认 `tag` 为 `daily_report`）；运动训练记录调用 `health.workouts`。
- **长尾协议扩展（`mijia.api`）**：
  - 未单独封装的长尾接口可通过 `mijia.api` 指定 `domain`（`iot`、`health` 或自动剥离路径前缀签名的 `healthapp`）发起加密调用。

## 错误码与排障建议

- `400`（`invalid_mijia`）：参数格式非法、区域不受支持、属性坐标格式错误或上游校验拒绝。
- `401`（`mijia_unauthenticated`）：尚未登录，或 `passToken` 已过期失效，提示用户在终端重新扫码登录。
- `403`（`mijia_forbidden`）：小米云拒绝设备访问权限，或触发本地 `controlPolicy` 只读拦截。
- `404`（`mijia_not_found`）：目标设备、体脂秤成员或 `MIoT-Spec` 规格不存在。
- `413`（`mijia_limit`）/ `429`（`mijia_rate_limited`）：响应超出 `maxJsonBytes` 上限，或触发小米云限流。
- `502`（`mijia_upstream`）/ `504`（`mijia_timeout`）：小米云上游异常、目标蓝牙或局域网设备当前休眠离线不可达（如上游状态码 `-704220043`），或扫码等待超时。
