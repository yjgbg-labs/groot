---
name: kube
description: 通过Groot管理Kubernetes集群、声明式应用同步及端口转发时使用
---

# Kubernetes

当用户要求在 Kubernetes 集群中预览或同步结构化资源清单、查询或删除受跟踪的声明式应用、直接调用 Kubernetes REST API，或启动、查看、停止托管端口转发隧道时，使用本 skill。项目构建编排与 `./k8s` 目录交付规范结合 `mise` skill 执行。

## 核心约定

- 统一通过 Groot 服务端的 `kube` 命名空间及其子命名空间（`kube.app`、`kube.portForward`）执行，调用前先按需检索最新工具签名，零外部 `kapp` 进程依赖。
- **Kubeconfig 自动发现顺序**：优先读取配置项 `kube.kubeconfig`（或服务环境变量 `KUBECONFIG`），其次读取 `~/.kube/config`，均不存在时回退读取本机 `microk8s` 内置集群配置。
- **声明式应用生命周期（`kube.app`）**：
  - 提供 `list`、`diff`、`sync`、`status`、`delete` 五项操作，完全在服务端进程内基于原生 API Discovery 与 Server-Side Apply（默认 `fieldManager` 为 `groot-kube`）实现。
  - `diff` 与 `sync` 接收目标应用名 `app`、结构化资源对象或数组 `resources`，以及可选的 `context`、`namespace`、`diffMask`（默认 `true`，自动脱敏 Secret 字段）、`prune`（默认 `true`，自动清理已移除的孤儿资源）、`waitReady`（默认 `true`，等待工作负载就绪）与 `waitTimeout`（省略时沿用 `kube.syncTimeout`）。
  - 每个应用在元数据命名空间（默认 `kube.appNamespace`）下通过名为 `groot-app-<app>` 的 `ConfigMap` 记录归属资源引用；`sync` 按“Namespace / CRD → 配置 / RBAC / 存储声明 → Service → 工作负载 → 其他”依赖层级提交，`delete` 与孤儿清理按逆序执行。
  - `sync`、`delete` 及非只读的 `rest` 请求受 `kube.controlPolicy` 约束；设为 `readonly` 时服务端拒绝写操作，但 `diff`、`status`、`list` 依然可用。
- **原生直连 REST（`kube.rest`）**：
  - 服务端直接解析 kubeconfig 中的 CA、客户端证书与私钥（兼容 PKCS#8 与 PKCS#1 RSA）或 Bearer Token 建立原生 HTTP/mTLS 请求，支持任意以 `/` 开头的集群 API `path`、`method`（默认 `GET`）、`query`、`headers`、`body` 或 `rawBody`。
- **托管端口转发（`kube.portForward`）**：
  - `start` 指定目标资源 `target`、`remotePort`（`1`–`65535`）、`namespace`（默认 `default`）、`address`（默认 `127.0.0.1`）及可选 `localPort`（省略或传 `0` 时自动分配空闲端口），绑定就绪后返回实际 `localPort` 与隧道 `id`；支持通过 `list`（`includeStopped` 默认 `false`）查看，通过 `stop` 按 `id` 或 `all` 终止，服务退出时自动回收子进程与临时凭据。

## 配置项与错误码约定

- **热加载配置（`$GROOT_HOME/application.conf` 的 `kube` 段）**：
  - `kubeconfig`（默认空字符串，回退 `KUBECONFIG`）、`defaultContext`（默认空字符串，取 `current-context`）、`appNamespace`（默认 `default`）、`fieldManager`（默认 `groot-kube`）。
  - `kubectlBinary`（供端口转发使用，留空时自动探测系统客户端或 `microk8s` 内置客户端）、`microk8sBinary`（默认 `microk8s`）。
  - `controlPolicy`（默认 `allow`，可选 `allow` 或 `readonly`）。
  - `timeout`（单次 API 超时，默认 `30s`）、`syncTimeout`（同步就绪等待超时，默认 `5m`）、`portForwardStartupTimeout`（默认 `15s`）、`maxResponseBytes`（默认 `4 MiB`，范围 `1 KiB`–`64 MiB`）、`maxPortForwards`（默认 `32`，范围 `1`–`256`）。
- **错误状态码**：
  - `400`（`invalid_kube`）：参数、资源清单或 kubeconfig 非法。
  - `401`（`kube_unauthenticated`）/ `403`（`kube_forbidden`）：集群认证失败、RBAC 权限不足，或被 `kube.controlPolicy` 只读策略拦截。
  - `404`（`kube_not_found`）：目标上下文、受跟踪应用、集群资源或端口转发隧道不存在。
  - `409`（`kube_conflict`）：Server-Side Apply 字段归属冲突或资源状态冲突。
  - `413`（`kube_limit`）：响应体积超出 `maxResponseBytes` 或活动转发数超出 `maxPortForwards`。
  - `502`（`kube_upstream`）/ `504`（`kube_timeout`）：API Server / 端口转发异常，或工作负载就绪等待超时。
