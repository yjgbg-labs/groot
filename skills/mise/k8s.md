# Kubernetes 交付参考

本文是 `mise` skill 的按需专项参考，仅在项目涉及 Kubernetes 资源编排与集群交付时读取。任务编排遵循同目录 [SKILL.md](./SKILL.md)，集群底层接口细节遵循 `kube` skill。

## 核心动作与部署铁律

项目部署必须通过 `mise.toml` 中的部署任务调用 Groot 服务端的 `kube.app` 声明式应用同步能力（或既有项目显式配置的资源跟踪流程），严禁绕过归属清单直接手工向集群提交未跟踪的资源。

标准交付阶段：

- **清单组装**：从项目根目录 `./k8s` 下的资源定义（或部署脚本按环境参数组装的结构化资源对象列表）生成目标应用的完整期望状态，所有命名空间级资源显式声明所属 `metadata.namespace`。
- **差异预览（`kube.app.diff`）**：通过服务端 Server-Side Apply 的 dry-run 模式预检创建、更新、不变及待清理的孤儿资源明细，确认变更符合预期且默认开启 `diffMask` 脱敏隐藏 Secret 内容。
- **声明式同步（`kube.app.sync`）**：在服务端进程内按资源依赖顺序提交 Server-Side Apply，自动回收不再属于当前应用的孤儿资源（`prune` 默认 `true`），更新集群内的应用归属 ConfigMap，并按需等待工作负载就绪（`waitReady` 默认 `true`）。

## 关键参数与默认值

- **`app`（必填）**：全局唯一且长期稳定的应用名称标识，严禁使用临时 worktree 目录名或随机字符串。
- **`resources`（必填）**：目标应用的完整 Kubernetes 资源 JSON 对象或数组；空资源列表或非法清单在提交前即被拒绝，下线整个应用应显式使用 `kube.app.delete` 而非提交空列表。
- **`context`**：目标集群上下文名称；省略时沿用服务端 `kube` 配置的默认上下文（本机集群通常为 `microk8s`）。
- **`namespace`**：存放应用归属跟踪 ConfigMap（名称固定为 `groot-app-<app>`）的命名空间；省略时默认取服务端 `kube.appNamespace`（默认 `default`），与应用业务资源自身的命名空间相互独立。
- **`diffMask`**：布尔值，默认 `true`，在差异与同步结果中自动对 Secret 字段脱敏。
- **`prune`**：布尔值，默认 `true`，在新资源全部成功应用后自动按逆依赖顺序清理旧归属记录中已移除的陈旧资源。
- **`waitReady` 与 `waitTimeout`**：`waitReady` 默认 `true`，等待 Deployment、StatefulSet、DaemonSet 等工作负载就绪；`waitTimeout` 省略时沿用服务端 `kube.syncTimeout`（默认 `5m`）。

## 清单、机密与归属跟踪规范

- **工作负载与网络规范**：清单固定存放在项目根目录 `./k8s`；工作负载镜像或远端制品须固定明确版本号或摘要，拉取外部归档的初始化容器须先校验 `SHA-256`；对外或局域网暴露的 Service 通过 ExternalDNS 注解声明 `*.yjgbg.lab` 域名；容器须配置探针、资源配额与最小权限安全上下文。
- **机密安全边界**：严禁将明文密码、API 密钥或私钥写入 Git 仓库、配置模板或任务日志；应用所需的敏感凭据应预先存储在集群 Secret 中并通过 `secretKeyRef` 或卷挂载引用（同步前可先用 `kube.rest` 校验必需的外部 Secret 已存在，避免覆盖线上既有密钥），且不得将含明文机密的渲染结果落盘。
- **依赖排序与安全回收**：同步按“Namespace / CRD → ConfigMap / Secret / RBAC / PVC → Service → 工作负载 → 其余资源”顺序提交，应用删除与孤儿回收集严格按逆序执行；归属清单仅记录资源的 `apiVersion`、`kind`、`namespace` 与 `name` 元数据，提交中途失败时绝不误删既有资源。

## 常见错误排查

- **报 `403`（`kube_forbidden`）**：检查集群 RBAC 权限，或核查服务端 `application.conf` 中 `kube.controlPolicy` 是否被设为 `readonly`（只读模式下仅允许 `diff`、`status`、`list`）。
- **报 `409`（`kube_conflict`）**：目标资源的字段管理权与其他控制器或手工修改冲突，先用 `kube.app.diff` 与 `kube.app.status` 核查归属关系，确认无误后再统一收归 `groot-kube` 管理。
- **报 `504`（`kube_timeout`）**：工作负载未能在 `waitTimeout` 内就绪，通过 `kube.app.status` 或 `kube.rest` 查询对应 Pod 事件、镜像拉取状态与容器日志定位根因。
