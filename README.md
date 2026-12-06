# Groot

项目包含四个组件，通过 HTTP/OpenAPI 与 SSE 协作：

```text
server/                 Scala/JVM HTTP 服务端
  src/                  业务与 HTTP 框架、Scala 测试
  test/                 服务部署检查
cli/                    Scala Native 命令行程序
  src/main/scala/       动态 OpenAPI 命令、同步 HTTP
  test/                 命令行与安装检查
plugins/                AI 客户端宿主插件
  agy/                  Scala Native Antigravity Code Mode 插件与 Hooks
  opencode/             TypeScript/Bun OpenCode V2 插件
widget/                 原生桌面悬浮窗客户端
  macos/                Swift/AppKit 客户端与协议测试
  windows/              C#/WinForms 客户端与协议测试
  scripts/              跨端远程构建和登录启动项安装
AGENTS.md               项目开发与交付约定
skills/                 内置 skills，OpenCode 全局目录链接至此
config.env              JDK、安装路径及服务参数
mise.toml               构建、测试和交付编排
```

CLI 与各宿主插件各自拥有实现与依赖，没有共享代码或 workspace 包引用。
CLI 与 Antigravity 插件直接编入 Native 可执行文件；OpenCode 插件打成独立 JS bundle。
服务端使用 Scala 3.9.0 LTS 和 JDK 25，编译器及依赖版本集中在 `server/project.scala`。

## 项目任务

在项目根目录执行：

| 命令 | 操作 |
| --- | --- |
| `mise run server-test` | Scala 服务端测试和服务部署检查 |
| `mise run chrome-test` | 真实 headless Chromium 生命周期和页面自动化集成测试 |
| `mise run server-deploy` | 服务端测试、JAR 构建、user service 安装及健康检查 |
| `mise run cli-deploy` | Native 编译、CLI/安装检查及安装 `groot` |
| `mise run agy-test` | Antigravity 插件 Scala 单元测试 |
| `mise run agy-deploy` | Native 编译、端到端测试及安装 Antigravity `groot` 插件与内置 skills |
| `mise run opencode-test` | OpenCode 插件依赖安装、类型检查、bundle 构建及测试 |
| `mise run opencode-deploy` | OpenCode 插件构建、测试及安装至 `$OPENCODE_PLUGIN_DIR` |
| `mise run widget-test` | 在目标 Mac 编译客户端并运行 Swift 协议测试 |
| `mise run widget-build` | 测试后构建、签名 macOS app，并取回校验后的归档 |
| `mise run widget-deploy` | 构建后安装 macOS app、配置和登录启动项 |
| `mise run widget-windows-test` | 在 Windows 运行 SSE、HTTP 和配置协议检查 |
| `mise run widget-windows-build` | 测试后构建 Windows 原生客户端并取回校验后的归档 |
| `mise run widget-windows-deploy` | 构建后安装 Windows 客户端、连接配置和交互式登录任务 |

每个组件独立部署，只处理自身制品。
server/cli/plugins 需要只构建和验证时，可以执行 `CHECK_ONLY=1 mise run <部署任务>`；widget 使用 `widget-build`。
server/cli/plugins 使用已有本地构建产物时，执行 `INSTALL_ONLY=1 mise run <部署任务>`；
它跳过组件构建，`server-deploy` 的 `server-test` 与 `agy-deploy` 的 `agy-test` 依赖仍会执行。
两个开关同时设置时，只检查本地产物存在且非空，不安装；前置依赖测试仍会执行。

服务端的负向测试会故意触发 HTTP 500，并捕获、断言预期的请求错误日志。
测试失败和非预期错误仍会正常输出；部署结果以测试汇总、mise 的任务结果和退出码为准。
JDK 25 下仍可能出现 `scala.runtime.LazyVals` 的 `Unsafe` 弃用警告：MUnit、Circe 等依赖的旧式 lazy val 字节码仍调用兼容实现，该警告不表示测试或部署失败。

## 本机交付约定

server/cli/plugins 在本机完成构建与安装，交付方式为构建、测试后直接安装到目标目录：

- CLI：将 `cli/dist/groot` 移动到 `~/.local/bin/groot`。
- 服务端：将 `server/dist/groot.jar` 安装到 `$SERVER_INSTALL_ROOT/server/groot.jar`，然后重启 user service 并检查健康状态。
- Antigravity 插件：将 `plugins/agy/dist/groot-agy`、插件配置及 `skills/` 安装到 `$AGY_PLUGIN_DIR`。
- OpenCode 插件：将 `plugins/opencode/dist/index.js` 直接安装为 `$OPENCODE_PLUGIN_DIR/groot.ts`。
- Widget：Mac 通过 SSH 在 `WIDGET_MAC_HOST` 构建并安装至 `~/Applications/GrootWidget.app`；Windows 通过 `shell.execute` 的 `windows` 环境构建并安装至 `%LOCALAPPDATA%\GrootWidget\app`，详见 [widget/README.md](widget/README.md)。

`config.env` 集中配置 JDK 和安装目标；服务端、CLI、插件分别部署。
无需为本机交付设置对象存储上传、下载或远程制品版本参数。

默认安装位置可通过同名环境变量覆盖：

- `SERVER_INSTALL_ROOT`：`~/.local/share/groot-http`；`SERVER_SERVICE`：`groot-http.service`
- `CLI_BIN_DIR`：`~/.local/bin`，命令入口为其中的 `groot` 普通可执行文件。
- `AGY_PLUGIN_DIR`：`~/.gemini/config/plugins/groot`，Antigravity 插件包（含 Scala Native `bin/groot-agy`、`mcp_config.json`、`hooks.json`、`rules/AGENTS.md` 与 `skills/`）。
- `OPENCODE_PLUGIN_DIR`：`~/.config/opencode/plugins`，插件入口为其中的 `groot.ts` 独立 bundle。
- `GROOT_HOME`：`~/.config/groot`，保存调度、任务、状态、SQLite 和 Widget 数据。

CLI 安装会移走 `cli/dist/groot`，再次安装前需重新构建；服务端和插件保留 `dist` 产物。

已有安装升级时，先停止并禁用原 user service，将数据迁移到上述目录（或用对应环境变量指定已有目录），
同步更新调度脚本的绝对路径，再部署 `groot-http.service`。OpenCode 插件 ID 为 `groot`，升级时替换原插件入口及显式配置。
客户端环境变量统一为 `GROOT_BASE_URL`、`GROOT_PORT`；插件还支持 `GROOT_OPENAPI_URL` 和 `GROOT_TOKEN`。

开发环境使用 Bun、groot、mise、JDK 25、Scala CLI 和 curl；
通过 `mise exec java@temurin-25 -- …` 选择 JDK 并执行命令。
`config.env` 的 `JDK_VERSION` 默认 `temurin-25`，可覆盖为包含发行商的具体版本。
systemd 使用 mise 的绝对路径启动 Java；部署时先准备并验证 JDK，服务启动时关闭自动安装。
Native 编译还需要 Clang 和 libcurl 等开发库，
`cli-deploy` 会在需要时准备用户级工具链缓存。所有流程直接定义在 `mise.toml` 中，
由本机 mise 执行，无需 Groot 服务在线。首次使用先阅读配置并执行 `mise trust ./mise.toml`。

## 使用

```sh
groot --help
groot health
groot schedule new --name hello --body '{"script":"/home/user/.config/groot/scripts/hello.js","every":"1h"}'
mise run -j 2 server-test
```

服务端固定监听 `0.0.0.0:18080`，不读取端口环境变量；CLI 和插件默认连接
`http://127.0.0.1:18080`。客户端可用 `GROOT_PORT` 覆盖默认端口，或通过
`GROOT_BASE_URL` 指定完整的 HTTP(S) 地址。CLI 每次从服务端加载 `/openapi.json`，帮助中的程序名
取调用文件/软链接的原始名称。

CLI 对服务端声明的字符串参数 `cwd` 自动传入本机当前目录的绝对路径，并隐藏对应的命令行参数。
该机制适用于任意命令；用户无需提供 `cwd`，也不能通过参数覆盖它。

请求体按 OpenAPI 选择格式：`application/json` 使用 JSON，`text/plain` 使用 UTF-8 原文。
`--body` 直接传对应内容，也支持 `@文件` 或 `-` 从本机文件/标准输入读取。
普通参数使用 `--参数名`；存在同名参数时，使用 `--query.name`、`--header.name` 等位置限定形式。
CLI 与插件在同时声明两种格式时优先选择 JSON；纯文本请求体要求 string schema。

CLI 遇到成功响应的 `Content-Type: text/event-stream` 时，会像 `tail -f` 一样
持续打印每个 SSE 事件的 `data` 内容，并立即刷新控制台，支持管道与重定向。
JSON 数据保持原文，多行 `data:` 合并为多行文本；心跳注释和 `event`、`id`、
`retry` 字段不打印。流结束时退出，按 `Ctrl+C` 可中断；连接断开后不自动重连。
命令请求不设置总传输时限，以支持长时间、间歇性事件流；OpenAPI 发现仍限时 30 秒。

服务端可返回 `Shell("...")`（`application/x-sh`）。`groot` 完整接收成功响应后，
在本机用 `/bin/sh -c` 执行脚本，继承当前目录、环境及标准输入/输出/错误，
并使用脚本的退出码退出。示例见 [服务端 Shell 返回类型](server/README.md#client-side-shell-scripts)。

OpenCode 插件在 setup 时发现命令并注册 Code Mode 工具及 namespace，返回清理函数。
支持通过插件 options 配置 `baseUrl`、`schemaUrl`、`headers`、`tokenEnv`、`timeoutMs`。
安装后的入口由 OpenCode 自动发现，文件变更自动加载。

### 临时选择 JDK

使用 Rust 编写的 [mise](https://mise.jdx.dev/) 管理 JDK，安装方式见其
[官方安装文档](https://mise.jdx.dev/installing-mise.html)。无需配置交互式 shell 激活。

```sh
mise exec java@temurin-25 -- java --version
mise exec java@temurin-21 -- ./gradlew test
mise exec java@temurin-25 -- sh -c 'javac Main.java && java Main'
```

mise 自动安装缺失的 JDK，为子进程设置 `JAVA_HOME` 和 `PATH`，继承当前目录及标准输入/输出/错误。
构建、测试和 systemd 服务均使用同一 `JDK_VERSION` 配置；JDK 选择与 Java 启动不依赖 Groot HTTP 服务。

### JavaScript 调用参数

Code Mode 和 GraalJS 使用相同的参数规则，由命令声明自动映射：

```js
// 普通参数直接放在顶层；混合参数时保留 body。
await tools.schedule.new({
  name: "example",
  body: {every: "5m", script: "/home/user/.config/groot/scripts/hello.js", enabled: false}
});
await tools.schedule.reset({name: "example"});

// 命令只声明请求体时，直接传入请求体对象。
const config = (await tools.schedule.config.read()).body;
await tools.schedule.config.write(config);
```

- `path`、`query`、`header`、`cookie` 参数都按名称放在顶层，SDK 根据声明还原 HTTP 位置。
  同一命令的参数名必须唯一；有请求体时，`body` 保留给请求体，不能再用作普通参数名。
- 是否直接接收请求体由完整声明决定；即使普通参数全是可选参数、调用时全部省略，仍使用 `{body: ...}`。
  仅请求体命令也支持直接传原始文本字符串或声明允许的其他 JSON 值，不会特殊解释业务字段 `body`。
- 无参数命令可省略输入；省略参数或传 `undefined` 表示未提供输入，显式 `null` 则作为实际值校验。
- 旧调用需去掉参数位置包装；仅请求体命令还需去掉外层 `body`。返回仍为 `{status, headers, body}`。
  CLI 参数与 HTTP/OpenAPI 契约保持原有格式。

### 会话通知（OpenCode 与 Antigravity 服务端直投）

Groot Server 在服务端通过可组合的 Scala `PartialFunction`（`NotifyDeliverer`）按 `targetSessionId` 格式直接向本机运行时投递通知，客户端无需维护常驻 SSE 订阅或 Sidecar 桥接进程：

- **OpenCode 会话（`^ses[A-Za-z0-9_-]{1,125}$`）**：读取 `${XDG_STATE_HOME:-~/.local/state}/opencode/service.json`（校验 `pid` 存活与可选 Basic 认证密码），直接调用 `POST /api/session/:sessionID/synthetic`（`delivery: "steer"`, `resume: true`）。`description` 最多保留 120 个 Unicode 码点（超长取前 117 个码点追加 `...`，不拆开 emoji 代理对），并用稳定的 `msg_notify_<通知ID>` 保证重试幂等。
- **Antigravity 会话（UUID）**：扫描 `~/.gemini/antigravity/daemon/ls_*.json` 中存活的 `language_server` 实例（按最新修改时间排序，多实例自动故障转移），直接通过 Connect-RPC `POST /exa.language_server_pb.LanguageServerService/SendAgentMessage`（携带 `x-codeium-csrf-token`）唤醒目标对话。

Code Mode 与 GraalJS 统一使用隐式绑定当前会话的 `notify.when`、`notify.at`、`notify.list`、`notify.cancel`；`notify.send` 仅对 CLI 暴露用于手动调试：

```sh
groot notify send --targetSessionId ses_xxx --message "构建已完成"
```

- `message` 必须非空，UTF-8 上限为 64 KiB；未匹配任何投递偏函数的会话 ID 返回 `400 invalid_notify`。
- 目标运行时未启动或不可达时返回 `409 notify_offline`，目标会话不存在时返回 `404 notify_not_found`；在 `notify.when` / `notify.at` 中由调度器按 `notifications.deliveryRetry` 策略自动退避重试。

### GraalJS 定时任务与重试

`schedule` 使用 `script` 指向服务端 JavaScript 文件的绝对路径，每次成功提交的周期执行和重试都有独立的 GraalJS 任务 ID。
脚本可用 `console` 和声明自动生成的 `tools.*`（含 `tools.http`、`tools.shell.execute`）；宿主命令通过命名 Shell 环境执行，JS 环境不提供 Bun/Node 模块。
内联 `source`、`command`、`cwd` 和运行状态字段会被拒绝。旧配置升级前应先备份，将源码保存为文件后通过 API 写入路径。

```json
{
  "every": "5m",
  "script": "/home/user/.config/groot/scripts/health.js",
  "cpu": "1s",
  "timeout": "30s",
  "retry": {"maxRetries": 3, "delay": "1s", "backoff": 2, "maxDelay": "30s"},
  "enabled": true
}
```

- `cpu`、`timeout` 和 `retry` 可省略，默认值如上；超时不计 GraalJS 排队时间。
- `maxRetries` 是额外重试次数（0–100，0 禁用），默认共最多 4 次尝试；失败后等待 1、2、4 秒。
  第 n 次失败的延迟为 `min(delay × backoff^(n-1), maxDelay)`，从实际终态时间开始计算。
- 脚本错误、超时、资源超限、取消、中断及提交失败都会进入重试。重试优先于普通周期，
  等待期间释放逻辑资源；所有尝试都遵循同名不重叠和资源配额。
- 普通周期按最近一次尝试开始时间加 `every` 计算；成功或重试耗尽后恢复周期调度，
  新周期的 `attempt` 从 1 开始。到期时由单次定时器唤醒，且可能等待资源。
- `list` 包含 `lastTaskId`、`lastTaskState`、`lastFinishedAt`、`lastError`、`attempt`、`nextRetryAt`。
  `status=retrying` 表示待重试，`queued` 表示等待调度资源；GraalJS 内部排队状态见 `lastTaskState`。
  `lastExitCode` 是兼容结果标记：成功 0、取消/中断 143、其他失败 1，并非进程退出码。
- `schedule log` 聚合尝试日志，运行期间包含实时输出；可按 `lastTaskId` 查询 `graaljs status/logs`。
  删除任务保留历史日志。崩溃恢复可能重复一段日志，脚本副作用应具备幂等性。
- 调用 GraalJS `start` 后，从返回的 `GraalTask.id` 获取 ID 并持久化；重启核对已保存 ID 的真实结果和重试状态。
  接受提交成功但 ID 尚未保存时崩溃造成的重复提交窗口。服务关闭等待活动 Context 清理完成。
- `new`、`reset`、删除或修改任务定义会清空运行记录及待重试；已提交的旧任务可以完成，
  其结果不会覆盖新配置，也不会触发旧定义的重试。同名新任务等待旧 Context 完成后再运行。
  完整配置写入会保留未修改任务的状态。

完整操作见 [schedule skill](skills/schedule/SKILL.md)。

#### 提交时校验脚本内容

- `script` 是服务器本地路径，不是客户端路径、URL 或 `file:` URI；文件须为非空 UTF-8 JavaScript，最大 1 MiB。
- 每次周期执行和重试提交前读取脚本内容并计算 SHA-256；不依赖文件事件或大小/mtime 判断内容是否变化。
  schedule 维护最多 128 项、按访问顺序淘汰的 `SHA-256 → org.graalvm.polyglot.Source` LRU，跨文件路径共享相同内容。
  Source 名称及 URI 基于哈希；缓存命中复用原生对象，未命中时用本次读取的同一份字节解码并构建 Source。
- GraalJS `start(source: Source, cpu, timeout)` 直接接收原生 Source，内部 submit 为 private；不管理文件或 LRU。
  每个任务持有提交时的 Source 引用，并把其实际执行文本持久化到数据库，LRU 淘汰不影响已提交任务。
  已提交（包括 GraalJS 内部排队）的任务继续执行旧快照；尚在等待 schedule 逻辑资源的任务和后续重试在提交时重新读取文件。
- 文件更新在下一次提交时生效，不重置周期、尝试次数或打断正在运行的 Context。
  缺失、不可读、空文件、编码或大小错误会使后续尝试以 `source_error` 失败并按策略重试，不回退到旧源码。
  这些错误发生在提交前，由 schedule 记录，`lastTaskId` 为空；语法或执行错误在 GraalJS 中产生实际任务 ID。
  语法错误由隔离 Context 执行时报告；修复文件后下次尝试自动使用新版。
- 不创建文件 watcher 或轮询定时器；旧内容按 LRU 容量淘汰，关闭 scheduler 时释放缓存引用。
  建议通过原子替换更新脚本，避免并发就地写入时读取到中间内容。
  HTTP/CLI 的 `graaljs submit` 由文本适配层构建原生 Source，继续支持一次性内联 JavaScript。

调度采用事件驱动：启动时恢复状态，创建/修改/删除/reset/资源配额变更和任务完成时唤醒调度，
平时仅等待最近一次执行或重试的截止时间。队列等待资源释放事件；没有可到期任务时无限等待，
不按秒扫描配置或状态文件。事件合并为一个待处理信号，较早的新任务会中断旧定时器并重新计算。
仅内部 I/O/结果持久化错误使用 1–30 秒指数退避恢复，避免异常时忙循环。

完整调度配置现在仅包含 `jobs`（旧文件的 `resources` 与 `tickMs` 可读取但被忽略，通用逻辑资源池已下沉至 `application.conf` 的 `graaljs.resources`）。
配置通过 API 更新会立即唤醒调度。`every: "0ms"` 表示前次完成后立即再次执行。

### Shell 环境与执行

`shell.execute`、`shell.env.add`、`shell.env.list`、`shell.env.delete` 是普通命令声明，统一对 CLI、Code Mode 和 GraalJS 暴露。
`execute` 接收 `{env, script, timeout?, cwd?}`；SDK 调用返回 `{status, headers, body}`，其中 `body` 为 `{exitCode, stdout, stderr}`。

实现集中在 `groot.shell`：`ShellService` 管理环境，单一 `ShellExecutor` 统一进程、SSH 连接、输出、超时与取消；
`ShellScripts` 仅封装各 Shell 的启动语法、传输编码和清理脚本。

环境注册表持久保存在 `$GROOT_HOME/shell/environments.json`，通过 API 管理；并发修改串行化，写入使用原子替换。
首次启动导入四个默认环境，之后以持久化注册表为准；删除的默认环境不会因重启被重新创建。

| 环境 | Shell | 执行位置 | 旧调用迁移 |
| --- | --- | --- | --- |
| `local` | `bash` | Groot 服务所在 Linux 主机 | `tools.bash({script, ...})` → `tools.shell.execute({env: "local", script, ...})` |
| `windows` | `powershell` | SSH 目标 `windows` | `tools.powershell({body, ...})` → `tools.shell.execute({env: "windows", script: body, ...})` |
| `mac` | `zsh` | SSH 目标 `weichenglong@100.64.0.5` | `tools.zshOnMac({body, ...})` → `tools.shell.execute({env: "mac", script: body, ...})` |
| `r6s` | `bash` | SSH 目标 `router@100.64.0.7` | `tools.bashOnR6s({body, ...})` → `tools.shell.execute({env: "r6s", script: body, ...})` |

旧四个顶层命令已移除。升级时同步更新定时任务脚本的调用名、`env` 和 `script` 字段。

```sh
groot shell env list
groot shell env add --body '{"name":"build","shell":"bash","target":"builder@host","idle":"5m"}'
groot shell execute --body '{"env":"build","script":"uname -a","timeout":"10s"}'
groot shell env delete --name build
```

```js
await tools.shell.env.add({name: "build", shell: "bash", target: "builder@host"});
const environments = (await tools.shell.env.list()).body;
const result = (await tools.shell.execute({env: "build", script: "uname -a"})).body;
await tools.shell.env.delete({name: "build"});
```

- `env.add` 接收 `{name, shell?, target?, idle?}`。`name` 为非空、无 NUL、最多 128 字符的唯一名称；重名返回 409。
- `shell` 为 `bash`（默认）、`zsh` 或 `powershell`；省略 `target` 表示本机 Bash，设置 `target` 表示 SSH。
  远程 Bash 支持 Linux，Zsh 支持 macOS，PowerShell 支持 Windows。目标可用 `user@host` 或服务用户 SSH 配置中的别名。
- `idle` 默认 `5m`，最短 `1s`；控制 SSH master 的空闲回收。新增环境不立即连接，首次执行时连接。
- 删除不存在的环境、执行不存在的环境返回 404。删除后不再接受新调用，已开始的调用继续完成，再释放该环境的 SSH 资源。
  可以立即重新注册同名环境，新旧调用的连接和生命周期相互独立。
- `timeout` 默认 `30s`，接受正整数 `ms/s/m/h/d`。`cwd` 仅支持本机 Bash；远程工作目录在脚本中用 `cd` 或 `Set-Location` 指定。

#### 本机 Bash（`local`）

```js
const result = (await tools.shell.execute({
  env: "local",
  script: "set -euo pipefail\nprintf 'hello\\n'\ndf -Pk /",
  cwd: "/home/user", // 可省略，默认服务的工作目录
  timeout: "10s"    // 默认 30s；接受正整数 ms/s/m/h/d
})).body;
if (result.exitCode !== 0) throw Error(result.stderr || `bash exit ${result.exitCode}`);
return result.stdout;
```

- Linux 上通过 `setsid` 在独立进程组中执行 `/bin/bash --noprofile --norc -c`，继承服务环境（去除 `BASH_ENV`），stdin 为 EOF。
- 脚本最多 64 KiB；stdout、stderr 并发收集，各最多 64 KiB，返回 UTF-8 文本（无效字节替换）。
- 非零退出码正常返回，由调用脚本决定是否抛错重试；参数错误、输出超限和命令超时会拒绝 Promise。
- 命令超时、SDK 调用取消、任务取消/超时/关闭会终止进程组及已发现的后代，完成清理后才释放任务。
- 命令正常返回时不终止后台进程；启动常驻进程须重定向其 stdin/stdout/stderr，避免继承调用的管道。
- GraalJS 的 CPU/内存额度只计 JS；子进程不计入这些额度。任务总超时仍会取消未完成的 Bash 调用。

#### Windows PowerShell（`windows`）

`shell.execute({env: "windows", script})` 通过服务器上的 OpenSSH 直连 Windows。
默认目标为服务用户 SSH 配置中的 `windows` 别名；本机指向 Headscale 地址 `100.64.0.6:22`、用户 `12394`。
使用现有 SSH 密钥和 known_hosts，非交互认证并严格校验主机密钥。

```sh
groot shell execute --body '{"env":"windows","script":"Get-Date; Get-Process | Select-Object -First 3","timeout":"30s"}'
```

```js
const result = (await tools.shell.execute({env: "windows", script: "Get-Date", timeout: "30s"})).body;
if (result.exitCode !== 0) throw Error(result.stderr || `PowerShell exit ${result.exitCode}`);
return result.stdout;
```

- 返回 `{exitCode, stdout, stderr}`；非零退出码正常返回，脚本自行决定是否抛错。
- UTF-8 脚本最大 64 KiB，多行和中文按原文传输；每路输出最多 64 KiB。
  使用 Windows PowerShell 5.1，关闭 profile 和交互提示，终止性脚本错误返回非零状态。
- HTTP body 是包含 `env` 和 `script` 的 JSON 对象，CLI 使用 `--body`，SDK 直接传入对象。
- `timeout` 在同一请求对象中指定，覆盖连接和执行时间，超时返回 504。
- 超时、取消或输出超限时，关闭本地会话并通过独立 SSH 会话请求终止本次 Windows 进程树，清理最多等待 5 秒。
  使用请求专属标记及 PID 创建时间定位进程；远程网络已断开时记录清理失败。
- OpenSSH `ControlMaster` 复用同一传输连接，每次调用创建独立会话和 PowerShell 进程；并发调用互不共享变量。
  空闲 **5 分钟**自动关闭，下次调用重连；服务正常关闭时释放自己持有的 master。
- `config.env` 的 `POWERSHELL_SSH_TARGET`、`POWERSHELL_SSH_IDLE` 仅在首次初始化注册表时设置 `windows` 的目标和空闲时长。
  SSH 配置和凭据属于运行服务的本机用户；命令不会在连接故障后自动重跑远程脚本。

#### macOS Zsh（`mac`）

`mac` 环境使用 `/bin/zsh`（已实测 5.9），默认经 Headscale SSH 连接 `weichenglong@100.64.0.5:22`。

```sh
groot shell execute --body '{"env":"mac","script":"print -r -- $ZSH_VERSION; sw_vers","timeout":"30s"}'
```

```js
const result = (await tools.shell.execute({env: "mac", script: "pwd; print -r -- '你好🙂'", timeout: "30s"})).body;
if (result.exitCode !== 0) throw Error(result.stderr || `Zsh exit ${result.exitCode}`);
return result.stdout;
```

- HTTP/CLI body 使用 `{env, script, timeout?}` JSON 对象，`timeout` 默认 `30s`。
- 返回 `{exitCode, stdout, stderr}`，非零退出码正常返回。
- 实际执行 `/bin/zsh -f`，非交互、非登录模式，默认从远程用户 home 开始；每次调用使用独立 shell、临时脚本和进程组。
  UTF-8 脚本最大 64 KiB，每路输出最多 64 KiB；脚本从 stdin 按字节数传输，执行时 stdin 为 `/dev/null`。
- OpenSSH `ControlMaster` 复用连接，空闲 **5 分钟**释放，下次调用重连；服务正常关闭时释放所属 master。
- 超时、取消或输出超限时，清理本次远程进程组（包括通常继承该组的子进程），清理最多等待 5 秒。
  使用请求标记、进程启动时间和进程组身份校验；远程网络断开时记录清理失败。主动脱离进程组的守护进程自行管理。
- `config.env` 中的 `ZSH_ON_MAC_SSH_TARGET` 和 `ZSH_ON_MAC_SSH_IDLE` 仅在首次初始化注册表时设置 `mac` 环境。
  使用服务用户的 SSH 密钥及 known_hosts，严格校验主机密钥；执行故障不自动重跑脚本。

#### R6S Bash（`r6s`）

R6S 运行 Armbian/Debian 13，默认 shell 为 Bash 5.2。`r6s` 环境通过 Headscale SSH 连接 `router@100.64.0.7:22`。

```sh
groot shell execute --body '{"env":"r6s","script":"printf \"%s\\n\" \"$BASH_VERSION\"; uname -a","timeout":"30s"}'
```

```js
const result = (await tools.shell.execute({env: "r6s", script: "hostname; uptime", timeout: "30s"})).body;
if (result.exitCode !== 0) throw Error(result.stderr || `Bash exit ${result.exitCode}`);
return result.stdout;
```

- HTTP/CLI body 使用 `{env, script, timeout?}` JSON 对象，`timeout` 默认 `30s`。
- 返回 `{exitCode, stdout, stderr}`；非零退出码正常返回。
- 执行 `/bin/bash --noprofile --norc`，移除 `BASH_ENV`，以 `router` 用户从 home 目录执行；需要提权的命令可显式使用现有 `sudo -n`。
- UTF-8 脚本及每路输出各限 64 KiB，脚本通过 stdin 按字节数传输，执行时 stdin 为 `/dev/null`。
- OpenSSH ControlMaster 复用连接，空闲 **5 分钟**自动释放。每次调用独立 shell 和进程组；超时、取消、输出超限会清理本次进程组，清理最多等待 5 秒。
  主动脱离进程组的守护进程自行管理，网络断开时记录远程清理失败；连接故障不自动重跑脚本。
- `BASH_ON_R6S_SSH_TARGET`、`BASH_ON_R6S_SSH_IDLE` 仅在首次初始化注册表时设置 `r6s` 环境，使用服务用户的 SSH 密钥及 known_hosts。
- 路由器已安装官方 Tailscale 1.104.4，服务开机自启，加入 `https://headscale.yjgbg.com:28443` 的 `emma` 网络。
  节点名 `r6s`，地址 `100.64.0.7` / `fd7a:115c:a1e0::7`；关闭接管 DNS、接受子网路由、出口节点及 Tailscale SSH，使用现有 OpenSSH。
  `netfilter-mode=off` 配合 nftables 的 `tailscale0` 入站规则；systemd drop-in 在防火墙启动和 reload 后补回该规则。
  Mihomo hosts 中 `headscale.yjgbg.com` 指向 `49.235.170.57`，避免控制域名走 fake-IP。

### GraalJS 跨周期键值存储（KV）

`kv.set/get/clear` 是普通命令声明，仅 `exposeOn(graaljs)`，通过现有 SDK 调用。
键和值均为字符串；所有任务共享同一个键空间，建议用任务名前缀区分用途。

```js
const key = "my-task:last-value";
const previous = (await tools.kv.get({key})).body; // 不存在时为 null
await tools.kv.set({key, value: "下一周期读取的值"});
const removed = (await tools.kv.clear({key})).body; // 存在并删除返回 true，否则 false
```

- `set` 创建或覆盖值，成功响应无正文；空字符串按原样保存，与不存在的 `null` 区分。
- 键为 1–128 个字符，不含 NUL；值最大 64 KiB（UTF-8），支持多行和 Unicode，不做 trim 或 JSON 转换。
- 默认存储在与 `application.conf` 同目录的 `kv.jsonl`（默认 `~/.config/groot/kv.jsonl`），可在 `application.conf` 中通过 `kv.file` 自定义路径（支持绝对路径或相对于 `application.conf` 所在目录的相对路径，支持热重载）。
  每行一条 JSON 记录，单次操作原子提交，跨任务、周期、重试和服务重启保留；任务失败或被取消不会撤销已经提交的数据。
- 并发覆盖同一键时，最后提交的值生效；多个 `get/set` 调用组合不构成事务。

### 客户端暴露范围

`framework.rpcDsl.*` 提供 `exposeOn(cli, codemode, graaljs)`，可在 `commands` 或
`command` 中声明，也可在根 `httpApp` 中设置。默认三端可用，分组与子命令的限制取交集：

```scala
commands("reports") {
  exposeOn(cli, codemode, graaljs)
  command[String]("internal") {
    exposeOn(graaljs)
    handle { IO.pure("GraalJS only") }
  }
}
```

OpenAPI 的 `x-expose-on` 标注每个操作最终的客户端集合；CLI/Code Mode 据此过滤命令及空分组，
GraalJS 直接按服务端声明构建工具树。仅暴露给 GraalJS 的命令不开放外部 HTTP 路由。
继承规则与协议说明见 [客户端暴露范围](server/README.md#client-exposure)。

### GraalJS 脚本任务

```sh
groot graaljs submit --body 'return "hello"' --cpu 2s --timeout 30s
groot graaljs list
groot graaljs status --id gjs_xxx
groot graaljs result --id gjs_xxx
groot graaljs cancel --id gjs_xxx
```

`submit` 必须指定 `cpu` 和 `timeout`，支持正整数加 `ms/s/m/h/d`（另支持可选的隐式上下文参数 `sessionId`、`cwd`：传入后，当前任务内 SDK 调用同名参数的命令时将自动注入并从 JS 入参中隐去）。`cpu` 是 GraalVM
累计 guest CPU 时间限额；`timeout` 是开始执行后的墙钟超时，包含 Context 初始化、不包含排队。
`--body` 直接传入 JavaScript 源码，通过 `POST /graaljs/submit?cpu=2s&timeout=30s` 的
`text/plain` UTF-8 请求体发送，提交后保留源码快照。返回 JSON 包含任务 ID、状态和时间限制。
源码必须非空白，换行、引号和 Unicode 原样保留；错误定位使用 `<任务 ID>.graal.js`。

- 服务全局共享一个堆外 Native Image isolate（`spawnIsolate(true)`），通过 `application.conf` 的 `graaljs` 段统一管控内存、并发与通用资源池（均支持热更新）：
  - `engineBytes`：引擎与 JIT/AST 自身预留内存（默认 `64 MiB`）
  - `maxConcurrent`：最大并发运行脚本数（默认 `16`）
  - `taskBytes`：单脚本 JS 堆内存软上限（默认 `4 MiB`，对应 Context 的 `sandbox.MaxHeapMemory`）
  - `resources`：通用命名逻辑资源总容量映射（默认空映射，支持任意非负有限数值令牌如 `adb`、`cpu` 等）；任务（含 `graaljs submit`、`schedule`、`notify.when`）可声明 `resource`，排队扫描允许无冲突任务跳过队头，但会将被跳过任务声明的资源预留计入已占用量，防止饿死队头。
  - 堆外 Isolate 总内存硬上限为 `engine.MaxIsolateMemory = engineBytes + maxConcurrent * taskBytes`（默认 `128 MiB`），热更新变更时引用计数平滑轮换 Isolate，不中断在途脚本。
- 使用 `SandboxPolicy.ISOLATED`；Context 隔离脚本状态。宿主文件、网络、Java 类、线程和进程访问受限。
  禁用内置 `console` / `print`（`js.console=false`、`js.print=false`），支持 JavaScript、顶层 `await`、顶层 `return` 以及 `tools.log.{debug,info,warn,error}` 结构化日志命令，执行结束后释放 Context。
- 队列最多等待 1024 个任务，满时返回 429；脚本与 JSON 返回值大小上限均为 1 MiB（返回值超限记为 `result_limit`）。

任务状态为 `queued → running → succeeded/failed`，运行时取消先进入 `cancelling`，Context
关闭后才变为 `cancelled` 并归还额度；排队中的任务直接取消。`cancel` 幂等。
`list` 只返回 `queued/running/cancelling`，结束任务仍能按 ID 查询 `status` 与 `result`。
`result` 默认等待任务完成后返回结构化 JSON 返回值（`wait=false` 时立即返回当前状态）。
CPU 超限、超时、内存超限和脚本异常分别记录明确的错误码。

脚本通过 `await tools.log.info(...)`（或 `debug`/`warn`/`error`，支持任意字符串或 JSON 值，运行时自动注入当前任务的 `taskId`，遵循 `log.level` 过滤并跳过 `AccessLog`）输出日志，与任务终态摘要一起以与 `AccessLog` 一致的单行 JSON（上限 8 KiB）写入服务端标准输出，由 `systemd`/`journald` 采集：

```json
{"type":"graaljs","event":"log","time":"2026-12-06T01:00:00Z","taskId":"gjs_xxx","level":"info","message":"你好"}
{"type":"graaljs","event":"task","time":"2026-12-06T01:00:00Z","taskId":"gjs_xxx","state":"succeeded","cpuTimeMs":18.42,"runTimeMs":70.1,"elapsedTimeMs":73.81,"hasResult":true}
```

`cpuTimeMs` 是专用执行线程从启动到 Context 清理完成的 CPU 时间，包含该线程上的初始化和宿主回调，
不包含后台 GC/JIT 线程；它与 GraalVM 的 guest CPU 限额计量范围有所不同。
`elapsedTimeMs` 是提交入队以来的总耗时，`runTimeMs` 是实际运行阶段耗时，正常运行中用单调时钟计时。
未执行或异常重启后无法恢复的 CPU 数据为 `null`。

任务状态、限制、时间、错误、按 SHA-256 去重的源码快照（`sources` 表）和 JSON 返回值保存到 `$GROOT_HOME/graaljs/tasks.sqlite3`（规范化 v2 表结构，旧版 v1 数据库启动时全量自动迁移替换并后台清理遗留 `logs/` 目录），SQLite 使用 WAL。
退出时终止活动任务；启动时将遗留的未完成任务标记为 `interrupted`，不自动重跑。
历史任务记录保留在本地；同一数据目录只允许一个服务实例持有。

#### 命令树 SDK

每个任务的 `tools` 对象自动包含当前 Scala server 暴露给 `graaljs` 的命令树，与 Code Mode 的命名、
参数格式和响应结构一致。命令声明增删后，SDK 随服务启动生成，无需维护独立的方法列表。
工具树由 Scala `ProxyObject` / `ProxyExecutable` 直接注入每个 Context；Promise、JSON 对象和错误
使用该 Context 的原生构造器创建，不加载额外的 JavaScript SDK 包装代码。
框架通过只读 `app.endpoints` 列表公开端点声明、`exposedOn` 和各端点绑定的 HTTP 调用入口。
`groot.graaljs.GraalCommandSdk(app)` 自行筛选暴露给 GraalJS 的端点，实现参数映射、同名校验、响应包装及 SDK 大小限制；
这些 SDK 规则全部位于 `groot/graaljs`，框架继续负责 HTTP 校验、中间件和执行。
工具方法统一使用小驼峰命名，例如 `schedule.list` 映射为 `tools.schedule.list()`，
`graaljs.result` 映射为 `tools.graaljs.result({id})`。
参数定义沿用 `/openapi.json`；GraalJS 内不提供 `search()`。

```sh
groot graaljs submit --cpu 2s --timeout 30s --body '
  const [health, jobs] = await Promise.all([
    tools.health(),
    tools.schedule.list()
  ]);
  return { health: health.body, jobsCount: jobs.body.length };
  // 带参数：await tools.graaljs.result({id: "gjs_xxx"})
  // 原始文本请求体：await tools.graaljs.submit({cpu: "1s", timeout: "5s", body: "return 42;"})
'
```

- 所有方法返回 `Promise<{status, headers, body}>`。普通参数放在顶层，混合参数保留 `body`，仅请求体命令直接接收请求体。
  无参数命令可省略输入。JSON 响应解码为对象；文本、Shell 和 SSE 响应作为字符串返回；空响应为 `null`。
  Shell 内容只返回文本，不自动执行；SSE 会等到流结束后返回完整文本。
- 非 2xx 响应拒绝 Promise，错误为 `ApiError`，包含 `operationId` 和 `response`（同样的响应结构）。
  调用经过本进程内的 HTTP 分发、参数校验和中间件，不建立额外的网络连接。
- 源码作为 async 函数体执行，支持顶层 `await` / `return` 和 `Promise.all` 并行调用。
  顶层 Promise 完成后结束任务；JSON 可序列化的顶层 `return` 值持久化在任务结果中（通过 `graaljs.result` 读取），需要写服务端标准输出日志时使用 `await tools.log.info(...)`。
  任务结束、超时或取消时会取消尚未完成的调用，并等待它们的清理完成后释放任务额度。
- 单脚本待完成并发 SDK 调用数不设硬上限（受单脚本 `taskBytes` 堆内存约束）；每次请求 JSON、响应正文及序列化后的响应均不超过 1 MiB。
  等待命令不占用 guest CPU，但仍计入墙钟超时。被调用命令的 JVM/外部工作不计入 JS 的 4 MiB 堆限制。
- `tools` 授予脚本与这些服务端命令相同的能力，包括修改定时任务、提交或取消其他 GraalJS 任务。
  它不是只读接口。独立提交的子任务具有自己的生命周期；父任务结束不会自动取消已提交的子任务。

#### HTTP 请求 `http`

`http` 在 `server/src/main/scala/groot/http/HttpRoutes.scala` 中通过
`command[HttpResponse]("http")` 和 `exposeOn(graaljs)` 声明。它进入 GraalJS 的命令树，
OpenAPI 标记为 `x-expose-on: ["graaljs"]`；CLI、Code Mode 目录及公共 HTTP 路由均按该声明过滤。
网络客户端由应用管理，执行经过统一 SDK 的参数校验、中间件、错误恢复和取消流程。

原 `fetch` 命令已改名为 `http`；已有脚本中的 `tools.fetch(...)` 需改为 `tools.http(...)`。

可以直接使用标准命令接口，响应体中的 HTTP 状态是目标网站的状态，原始字节以 base64 返回：

```js
const reply = await tools.http({
  url: "https://example.com/api/notes",
  method: "POST",
  headers: {"Content-Type": "application/json"},
  body: JSON.stringify({text: "hello"}),
  bodyEncoding: "utf8" // 二进制可传 base64 字符串并设置为 "base64"
});
return { status: reply.body.status, ok: reply.body.ok, bodyBase64: reply.body.bodyBase64 };
```

`tools.http` 完全由 `httpApp` 的命令声明映射，调用及返回遵循普通 SDK 的 JSON 契约。
该命令仅声明请求体，因此直接传入请求对象，其中的 `body` 字段是发往目标网站的正文。
HTTP 行为参考 [Code Mode fetch](https://github.com/anomalyco/opencode/blob/dev/packages/core/src/codemode/fetch.ts)：

- `url` 为绝对 HTTP/HTTPS 地址字符串，默认方法为 `GET`。`headers` 为名称到字符串值的对象。
  `body` 默认使用 UTF-8，自动设置 `text/plain;charset=UTF-8`；JSON 需自行序列化并设置请求头。
  二进制请求体使用 base64 字符串和 `bodyEncoding: "base64"`。
- Promise 在响应体读取完成后兑现，结果为标准 `{status, headers, body}` SDK 响应。
  内层 `body` 包含目标网站的 `url`、`status`、`statusText`、`ok`、`redirected`、`headers`、`bodyBase64` 和 `setCookies`。
  响应头名称统一为小写，`headers` 提供以逗号合并的视图，响应字节以 base64 保留。
  处理 Cookie 时使用 `setCookies` 字符串数组：它按最终响应中的顺序逐项保留 `Set-Cookie` 原值，
  包括 `Expires` 和扩展属性中的逗号；没有 Cookie 时返回空数组。
- 目标网站的 HTTP 4xx/5xx 正常返回数据，由调用方检查 `reply.body.ok` 或 `reply.body.status`。
  无效请求、连接错误和重定向循环返回命令错误 400，超出传输大小限制返回 413，请求超时返回 504；
  GraalJS 通过标准 `ApiError` 的 `response` 读取这些错误。
- 自动跟随最多 20 次重定向，跨源跳转移除认证与 Cookie 请求头；支持 gzip/deflate 解压。
  逗号分隔或多次出现的 `Content-Encoding` 按顺序组成编码链，再按逆序完整解压。
  编码链含不支持的编码时保留原始响应字节；响应头始终保留上游的编码和长度信息。
  每次请求默认 30 秒墙钟超时，覆盖重定向及响应体读取。
- 请求数据和解压后的响应体各限制为 1 MiB。命令的序列化请求与响应还受统一 SDK 的 1 MiB 限制；
  base64 与 JSON 开销也计入，因此可传输的原始字节数会更小。
  任务结束、取消或超时会取消在途命令，等待连接资源清理后释放任务额度。

#### 文件系统 `fs`

`server/src/main/scala/groot/fs/FsRoutes.scala` 声明普通 `commands("fs")` 命令组，并设置
`exposeOn(graaljs)`。通用 SDK 按声明生成 `tools.fs.*`，OpenAPI 发布暴露信息，公共 HTTP 路由与
CLI、Code Mode 目录按声明过滤。操作使用 **Groot 服务端的绝对路径**和服务进程的系统权限。

| 命令 | 输入 | 成功响应的 `body` |
| --- | --- | --- |
| `fs.read` | `path, encoding="utf8"` | `{content, encoding, bytes}` |
| `fs.write` | `path, body, encoding="utf8", mode="replace"` | `{bytes}` |
| `fs.stat` | `path` | `{kind, size, modifiedAt, linkTarget}` |
| `fs.list` | `path` | 按名称排序的 `{name, kind}[]` |
| `fs.mkdir` | `path, recursive=false` | `null` |
| `fs.copy` | `from, to, overwrite=false` | `null` |
| `fs.move` | `from, to, overwrite=false` | `null` |
| `fs.remove` | `path, recursive=false` | `null` |

```js
await tools.fs.mkdir({path: "/data/reports", recursive: true});
await tools.fs.write({
  path: "/data/reports/state.json",
  body: JSON.stringify({updated: true})
});
const state = JSON.parse((await tools.fs.read({path: "/data/reports/state.json"})).body.content);

const reply = await tools.http({url: "https://example.com/file.bin"});
if (!reply.body.ok) throw Error(`HTTP ${reply.body.status}`);
await tools.fs.write({
  path: "/data/reports/file.bin",
  encoding: "base64",
  body: reply.body.bodyBase64
});
```

- `write` 声明普通参数和文本请求体，`body` 是文件内容字符串；空字符串可创建空文件。
  `utf8` 读取严格校验编码，二进制通过 `base64` 保留原始字节。
- `replace` 默认以同目录临时文件写入、关闭文件后原子替换目录项；已有文件的 POSIX 权限位会保留。
  原子替换不受文件系统支持时返回错误。`create` 独占创建，已有目标返回 409；`append` 追加并在不存在时创建。
  写入、复制和移动的目标父目录必须已存在。
- `read` 和 `copy` 的源路径跟随符号链接，且只接受普通文件；写入和复制的目标拒绝符号链接及特殊文件。
  `stat` 返回最终路径项本身，`kind` 为 `file/directory/symlink/other`，`modifiedAt` 为 ISO 8601 时间，
  `linkTarget` 为链接原始目标字符串或 `null`。`list` 接受目录本身，展示直属链接的类型。
- `copy` 在服务端以固定大小的缓冲区复制文件内容；`overwrite=true` 使用与 `write` 相同的原子替换流程。
  `move` 移动文件、目录或链接本身，跨文件系统返回 409，不执行隐式复制加删除。
  `mkdir(recursive=true)` 创建缺失父目录，已有目录视为成功。
- `remove` 默认可删除文件、链接或空目录；非空目录需要 `recursive=true`。递归删除不跟随符号链接。
- 每次读写文件数据最多 1 MiB；目录枚举最多 1000 项，超出时返回 413，结果不截断。
  请求和响应还受通用 SDK 的 1 MiB 序列化限额约束，JSON 转义及 base64 开销计入其中。
  服务端 `copy/move` 的文件内容不经过 JS，可操作超过此传输限额的文件。
- 操作取消后等待文件句柄关闭及临时文件清理；原子替换发布前保留原目标。
  `create/append`、非覆盖复制以及递归删除可能已部分完成，取消和失败不回滚这些修改。
- 错误沿用标准 `ApiError`，通过 `response.body.code` 读取原因：400 无效路径或编码，403 权限不足，
  404 不存在，409 已存在、类型不符、非空目录或跨文件系统移动，413 超限，500 其他文件系统 IO 错误。

当前打包目标为 Linux AMD64，使用 GraalVM `25.4.4.1.1` Community isolate 和 SQLite JDBC
`3.54.1.0`，原生资源随 assembly JAR 交付；JDK 25 启动参数启用 `--enable-native-access=ALL-UNNAMED`。

### SQLite 环境与 SQL

`sqlite` 整组声明 `exposeOn(cli, codemode, graaljs)`，三端共享服务端的数据库与环境注册表。

```sh
groot sqlite env list
groot sqlite env add --name scratch
groot sqlite env import --name existing --path /absolute/server/path/data.sqlite3
groot sqlite execute --env scratch --sql "CREATE TABLE notes(id INTEGER PRIMARY KEY, text TEXT)"
groot sqlite execute --env scratch --sql "INSERT INTO notes(text) VALUES ('hello'); SELECT * FROM notes"
groot sqlite env delete --name scratch
```

- `add` 创建空数据库，返回 `{name, path, managed: true}`；同名注册返回 409，不覆盖已有环境。
- `import` 原地引用服务端已有的绝对文件路径，返回 `managed: false`。注册时只读校验，之后的
  查询能看到外部程序的更新，包括尚未 checkpoint 的 WAL 数据；SQL 写入也作用于原文件。
- `delete` 只删除名称绑定，保留数据库文件。正在执行的调用可以完成；后续按旧名称访问返回 404。
  可以使用返回过的 `path` 重新导入数据库；再次 `add` 同名环境会创建一个新的空文件。
- 环境名允许 Unicode，最多 128 个字符。托管文件使用随机文件名，不将环境名解释为路径。
- 注册表为 `$GROOT_HOME/sqlite/environments.sqlite3`，托管数据库位于
  `$GROOT_HOME/sqlite/databases/`。注册表持久化，同一目录只允许一个服务实例持有。
  已注册的数据库文件如果消失，执行报错，不会自动创建替代文件。

Code Mode 和 GraalJS 使用相同的调用：

```js
await tools.sqlite.env.add({name: "scratch"});
const result = await tools.sqlite.execute({
  env: "scratch",
  sql: "SELECT 42 AS answer, 'hello' AS text"
});
return result.body.results[0];
// {columns: ["answer", "text"], rows: [[42, "hello"]], changes: 0}
```

一次 `execute` 可包含多条 SQL，在同一个独立连接上按顺序执行，返回
`{results: [{columns, rows, changes}, ...]}`。支持注释、字符串中的分号、触发器与 `RETURNING`。
`columns` 保存列顺序及重复列名，`rows` 中每行按相同顺序排列；非查询语句的列与行为空。
`changes` 为该语句造成的行变更数，包含触发器，不是整个事务提交后的净变更数。

SQLite 默认逐语句自动提交。需要原子执行时，在同一次调用中使用 `BEGIN; ...; COMMIT;`；
首次错误会停止后续语句，已自动提交的数据保留，未提交事务在连接关闭时回滚。
临时表、连接级 PRAGMA 和事务状态只在本次调用内有效。

结果中的 NULL、文本、普通整数和浮点数使用对应 JSON 值。超出 JavaScript 安全整数范围的
整数用十进制字符串返回；BLOB 用 `{base64: "..."}` 返回，无穷浮点值用字符串返回。
SQL 上限为 1 MiB，超额返回 400；整次调用结果最多 10000 行、512 KiB，结果超额返回 413。可用 `LIMIT`
和选择所需列控制结果大小。取消调用会中断原生 SQLite 查询，并等待工作线程和连接清理完成。
数据库锁等待最多 5 秒，busy/locked 返回 503，约束冲突返回 409，普通 SQL 错误返回 400。

### 本地 mise 任务

在项目根目录执行 `mise run <任务>`。任务及依赖直接定义在 `mise.toml`，
由 mise 在本机运行，不经过 Groot HTTP 服务。项目默认并发数为 5，可用 `mise run -j 2 <任务>` 覆盖。

```sh
mise tasks ls
mise tasks validate
mise run --dry-run server-deploy
mise run server-test
```

- `depends` 声明前置任务，共享依赖只执行一次；依赖失败时下游不执行。
- `run` 继承调用者环境，在项目根目录执行；多行脚本使用 TOML 字面量字符串保留 shell 转义。
- `config.env` 继续由各任务的 shell 加载，保留环境变量覆盖和现有安装目标。
- 参数放在任务名前，例如 `mise run --continue-on-error -j 2 server-test ::: opencode-deploy`。
- 工具版本和 JDK 由 mise 管理；完整工作流程见 [mise skill](skills/mise/SKILL.md)。
