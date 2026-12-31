---
name: command
description: 创建、查看、热修改、删除或重置Groot动态GraalJS子命令时使用
---

# 动态 OpenAPI 命令编排模块

当用户要求在不修改或重编译服务端源码的前提下新增、查看、热更新、停用、删除或恢复基于 GraalJS 编排的 Groot 子命令（例如定制客厅影视/音乐一键起播策略、组合多模块原子驱动为终端与工具树可直接调用的一等子命令）时，使用本 skill。HTTP 域名触发归属 `webhook` skill，周期与定时触发归属 `schedule` skill，手柄组合键触发归属 `gamepad` skill，编译期新增底层驱动模块归属 `create-command` skill。

## 核心架构与职责边界

- **驱动与策略彻底解耦**：编译期 Scala 模块仅承担单一外部协议或本地进程的正交原子驱动（如 `bilibili`、`qishui`、`mpv`、`sway`、`gamescope`、`adb`、`decide`），跨模块业务编排与场景策略统一由 `command` 命名空间（`add`、`list`、`get`、`remove`、`reset`）托管为缓存的带参 GraalJS 函数。
- **实时挂载 OpenAPI 与全端同步**：动态命令持久化于共享键值存储键 `command:state`（落盘于 `$GROOT_HOME/kv.jsonl`）。每次新增、修改、启停、删除或重置后，服务端立即刷新 `/openapi.json` 及其 `ETag` 和内存工具路由表，无需重启服务或改动客户端，终端命令树、参数类型校验、帮助文档、Code Mode 与 GraalJS 工具树即时同步生效。
- **预置可热改媒体播放命令**：默认自动预置 `bilibili.play`、`mgtv.play` 与 `qishui.play` 三个内置动态命令（`builtin` 为 `true`）。未作人工改写时随服务端版本自动同步最新出厂定义；用户覆盖修改后标记 `modified` 为 `true` 并永久保留定制逻辑，也可随时按需单独或全量重置回出厂状态；用户显式删除内置命令后会记录墓碑标记，重启不会自动复活，直至执行重置。
- **防覆盖与无死锁嵌套保护**：
  - 严禁覆盖任何编译期静态模块命令，且禁止占用保留顶层命名空间 `command`、`graaljs` 与 `health`（冲突返回 `409`）。
  - 动态命令从 GraalJS 内部嵌套调用时，自动关联父任务以豁免顶层并发槽位阻塞（即使 `graaljs.maxConcurrent` 设为 `1` 也不会死锁），并按调用链深度上限拦截无限递归。

## 关键参数、默认值与约定

- **热加载配置（`$GROOT_HOME/application.conf` 的 `command` 段）**：
  - `enabled`：是否向 `/openapi.json` 与 HTTP 路由挂载动态命令，默认 `true`。
  - `seedBuiltins`：启动时是否自动挂载未删除的预置动态命令，默认 `true`。
  - `maxCommands` / `maxCallDepth`：动态命令总数上限默认 `256`（范围 `1`–`1024`），最大嵌套调用深度默认 `4`（范围 `1`–`8`）。
  - `defaultCpu` / `defaultTimeout`：未显式指定配额时的单次累计 CPU 时间上限（默认 `5s`）与墙钟超时上限（默认 `60s`）。
- **注册与更新（`add`）**：
  - `id` 为必填带命名空间标识（至少两段点号分隔，长度 `3`–`128`），`enabled` 默认 `true`。
  - 请求体包含：`description`（必填，`1`–`512` 字符）、可选顶层命名空间说明 `groupDescription`（`1`–`256` 字符）、参数定义列表 `params`（最多 `32` 项唯一参数名，禁止使用保留名 `body`、`help`、`cwd`、`sessionId`、`taskId`）、接收单参数对象 `args` 的异步脚本正文 `code`（上限 `1 MiB`）、暴露端列表 `exposeOn`（默认同时包含 `cli`、`codemode`、`graaljs`），以及可选的 `cpu`、`timeout` 与逻辑资源映射 `resource`。
  - `params` 每项支持 `paramType`（默认 `string`，可选 `string`、`integer`、`number`、`boolean`、`string_list`、`integer_list`）、`required`（默认 `false`）、与类型一致的 `default`、仅限字符串类型的枚举集合 `enumValues`、数值上下界 `minimum` / `maximum`、字符串长度 `minLength` / `maxLength` 以及正则表达式 `pattern`。
- **脚本内结构化错误约定**：
  - 脚本内调用底层工具抛出的 `ApiError` 若未捕获，会自动保留上游 HTTP 状态码与结构化错误码透传给调用方。
  - 脚本主动校验失败时，抛出以方括号包裹三位状态码与冒号分隔错误码开头的异常消息（支持 `400`、`401`、`403`、`404`、`409`、`413`、`422`、`429`、`502`、`503`、`504`），服务端会自动映射为对应的 HTTP 响应状态码与错误体。

## 错误码与排障建议

- `400`（`invalid_command` / `command_recursion_limit`）：命令标识或参数约束非法、脚本语法错误、逻辑资源未配置，或动态命令触发嵌套递归深度上限。
- `404`（`command_not_found`）：目标动态命令不存在，或对非内置命令调用了 `reset`。
- `409`（`command_conflict`）：尝试覆盖编译期原生命令或占用保留命名空间。
- `413` / `429` / `504`（`command_limit` / `cpu_limit` / `memory_limit` / `command_timeout`）：脚本源码超 `1 MiB`、沙箱资源耗尽或执行超时。
