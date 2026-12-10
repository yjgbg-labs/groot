---
name: kube
description: 通过groot管理Kubernetes集群（原生REST API、进程内Server-Side Apply应用管理kube.app及托管port-forward）时使用
---

# Kubernetes（groot kube）

当用户要求在 Kubernetes 集群中预览或同步 JSON/JS 资源清单、查询/删除声明式应用、直接调用 Kubernetes REST API，或启动/列举/停止 `port-forward` 隧道时，使用本 skill。

## 核心约定

- 统一通过 Groot 服务端的 `kube` 命名空间及其子命名空间执行，调用前先按需检索最新工具签名：
  - 原生集群操作：`kube.contexts`、`kube.rest`、`kube.portForward.{start, list, stop}`
  - 进程内应用管理：`kube.app.{list, diff, sync, status, delete}`（零外部 `kapp` 进程依赖）
- **Kubeconfig 自动发现顺序**：优先读取 `kube.kubeconfig`（或环境变量 `KUBECONFIG`），其次读取 `~/.kube/config`，若均不存在则回退执行 `microk8s config`。
- **声明式同步（`kube.app.diff` / `kube.app.sync`）**：
  - 完全在进程内通过原生 K8s API Discovery + **Server-Side Apply（SSA）** 实现，`diff` 使用 `dryRun=All` 返回结构化变更明细并自动脱敏 `Secret`。
  - 每个应用在 `appNamespace` 下以 `ConfigMap`（`groot-app-<app>`）记录归属资源清单，`sync` 按依赖层级（Namespace/CRD → Config/RBAC/PVC → Service → Workload → 其他）执行并自动清理孤儿资源（`prune: true`），支持等待工作负载 Ready。
  - 写操作（`kube.app.sync`、`kube.app.delete` 与非只读 `kube.rest` 方法）受 `kube.controlPolicy`（`allow` / `readonly`）约束；`kube.app.diff` 在 `readonly` 模式下依然可用。
- **直连 REST（`kube.rest`）**：
  - 服务端直接基于 kubeconfig 中的 CA、客户端证书/私钥（兼容 PKCS#8 与 PKCS#1 RSA）或 Bearer Token 建立原生 HTTP/mTLS 连接。
- **托管端口转发（`kube.portForward.{start, list, stop}`）**：
  - `start` 启动后等待绑定成功并返回实际监听的 `localPort`（`localPort` 省略或传 `0` 时自动分配）；服务退出或 `stop` 时自动清理子进程与临时 kubeconfig。

## 配置项约定

`$GROOT_HOME/application.conf` 的 `kube` 段支持热加载：

- `kubeconfig`：可选 kubeconfig 路径（支持多路径分隔），默认读 `KUBECONFIG`。
- `defaultContext`：可选默认上下文名（默认读取 kubeconfig 的 `current-context`）。
- `appNamespace`：应用清单 ConfigMap 所在 namespace，默认 `default`；`fieldManager`：SSA 字段管理者名称，默认 `groot-kube`。
- `kubectlBinary`：可选 `kubectl` 命令（供 `portForward` 使用，留空时依次探测 `kubectl` 与 `microk8s kubectl`）；`microk8sBinary`：默认 `microk8s`。
- `controlPolicy`：默认 `allow`，设为 `readonly` 时拒绝 `sync`、`delete` 及非只读 `rest` 请求。
- `timeout`（默认 `30s`）、`syncTimeout`（默认 `5m`）、`portForwardStartupTimeout`（默认 `15s`）、`maxResponseBytes`（默认 `4 MiB`）、`maxPortForwards`（默认 `32`）。
