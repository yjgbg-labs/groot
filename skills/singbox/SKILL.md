---
name: singbox
description: 管理路由器上的sing-box代理服务、订阅渲染、静态DNS与节点切换时使用
---

# Sing-box

当用户要求查看、启停、重载、同步订阅、编辑源配置、管理静态 DNS、切换代理节点或排查路由器上的 sing-box 时，使用本 skill。

## 核心架构与职责边界

- 统一通过 Groot 服务端的 `singbox` 命名空间操作，调用前先按需检索最新签名，不要裸跑远端命令直接手工覆盖线上文件。
- 采用控制面与数据面分离设计：
  - **控制面源配置**：保存在 Groot 键值存储的 `singbox:source` 键中（节点快照缓存于 `singbox:sub:<name>`），结构为标准 sing-box JSON 的直接超集：顶层仅扩展 `refreshInterval` 与 `subscriptions` 两个字段，并在根 `outbounds` 内的 `selector` / `urltest` 策略组对象上原地支持可选的 `use`（订阅名列表）、`filter`（白名单正则）与 `exclude`（黑名单正则）扩展属性；其余配置（`log`、`dns`、`inbounds`、`outbounds`、`route`、`experimental`）保持原生格式不变。
  - **数据面正式配置**：默认绑定 `r6s` 环境，远端可执行文件为 `/usr/bin/sing-box`，数据目录为 `/var/lib/sing-box`，配置目录为 `/etc/sing-box`，正式配置文件为 `/etc/sing-box/config.json`，服务单元为 `sing-box.service`。
- Groot 拉取订阅（自动识别原生 sing-box JSON 与 Clash YAML 两种订阅响应）后，按根 `outbounds` 中各 `selector` / `urltest` 组的 `use`、`filter` 与 `exclude` 规则原地展开候选节点 tag 列表、剔除全部扩展元数据字段，并仅将被引用的订阅节点本体追加至根 `outbounds` 末尾，渲染为纯标准 sing-box JSON 推送至路由器。
- 修改前先读取当前服务状态、订阅状态或源配置；修改完成后再次验证服务状态、代理组及近期日志。
- 回复中严禁泄露密码、订阅地址、token、secret、uuid 或私钥。
- 路由器上原有的 mihomo 服务管理仍归属 `mihomo`、`dns` 与 `proxy` skill，两者不要混用。

## 关键参数与限制

- **日志行数 `lines`**：默认 `100`，有效范围 `1`–`5000`；实时日志流仅面向终端场景。
- **容量上限**：源配置上限 `256 KiB`，渲染后的正式配置上限 `60 KiB`（优先格式化输出，体积超阈值时自动切换紧凑 JSON，仍超限返回 `413`），单个远程订阅响应上限 `5 MiB`。
- **自动刷新周期 `refreshInterval`**：默认 `1h`，设为 `0s` 时关闭后台定时拉取；远程拉取失败且 `allowStale` 为 `true` 时自动回退复用最近一次缓存的节点快照，防止线上节点被刷空。
- **历史备份保留数 `maxBackups`**：每次变更生成 `.bak.<UTC时间戳>` 备份，默认保留最近 `20` 份。
- **静态 DNS 地址 `addresses`**：底层写入 `type` 为 `hosts` 的 DNS Server `predefined` 映射，目标值须为合法的 IPv4 或 IPv6 字面量地址。

## 渲染推送与回滚机制

同步与配置写入在服务端互斥锁保护下执行：

1. 渲染产物与远端现有 `/etc/sing-box/config.json` 逐字节一致时直接跳过写盘与重载（`changed` 为 `false`）。
2. 先在远端临时目录调用 `sing-box check` 校验；语法、域名解析器或规则错误返回 `400`，线上配置保持原样。
3. 校验通过后备份原文件并原子替换正式配置。
4. 若 `sing-box.service` 当前处于 `active`，优先通过系统服务重载信号（`SIGHUP`）热生效（`reloaded` 为 `true`）；不支持重载或服务未运行时自动重启或启动服务（`restarted` 为 `true`）。

回滚操作会选取最新一份备份，校验通过后原子覆盖正式配置并热重载；无可用备份时返回 `404`。仅在用户明确要求，或确认刚提交的配置引发故障时执行回滚。

## 排障与风险提示

1. 先检查服务状态（关注 `activeState`、`subState`、`mainPid`、`version`）与订阅缓存状态（关注 `cachedNodeCount`、`protocols`、`lastError`）。
2. 再检查近期日志与代理组选路、延迟情况；展示配置内容时务必对订阅地址与密钥脱敏。
3. 停止、重启、写入配置或回滚会影响对应端口或代理流量，操作失败时先向用户报告核心错误信息再决定后续动作。
