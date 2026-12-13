---
name: create-command
description: 新增groot子命令或调整子命令骨架时使用
---

# 创建 groot 命令模块

当用户要求在 Groot 服务端新增命令组（自动同步暴露至 CLI、Code Mode 与 GraalJS `tools.*`）或调整模块骨架时使用本 skill。

## 核心约定

- **单模块自包含（`GrootModule[Service, Config]`）**：每个命令组位于 `server/src/main/scala/groot/<name>/`（禁止写入纯底座包 `groot.core.*`），入口为继承 `GrootModule[Service, Config]` 的顶层单例 `object <Name>Module`。
- **编译期自动发现**：`Main.scala` 通过 `ModuleMacros.discover[GrootModule[?, ?]]` 在编译期自动发现并挂载 `groot` 及其非 `core` 子包下的全部模块，**无需修改 `Main.scala` 或 `ApplicationConfig.scala`**。
- **配置与热更新**：
  - 需要配置段的模块：`object FooModule extends GrootModule[FooService, FooConfig]("foo", FooConfig())`，配置类派生 `JsonModel, Validator` 且所有字段必须携带默认值（禁止读取 `sys.env` 兜底）。`service(ctx, cfg)` 接收只读的 `Signal[IO, FooConfig]`（单次读取用 `cfg.get`，监听变更流用 `cfg.discrete`）。
  - 无需配置段的模块：`object FooModule extends GrootModule[FooService, Unit]`。
- **持久化边界**：所有跨重启状态统一通过 `ctx.kv`（`KvService`，键名加 `<module>:` 前缀，落盘于 `$GROOT_HOME/kv.jsonl`）持久化，禁止新增散落的自定义 JSON 或独立 SQLite 状态库。
- **参数与统一校验**：优先使用 `param[...]`（标量、Scala 3 `enum`、`Option[...]`、`List[...]` / `Vector[...]` 均原生支持，直接在块内写 `default`、`minimum`/`maximum`、`minLength`/`maxLength`、`pattern`、`constraint`），仅在载荷较大（脚本、文件内容、Markdown 正文、K8s 清单、任意嵌套 JSON）或需通过 CLI stdin 传入敏感凭据时才使用 `body[A]` / `body.text`。`body[A]` 会自动运行 `Validator[A]` 注解校验（`@nonBlank`、`@range`、`@duration`、`@nonNegativeDuration`、`@contract` 等，支持 `Option` 与集合元素），禁止在模块内重复手写静态字段或时长正则校验（仅保留依赖运行时动态状态的校验、解析转换器或 `413` 容量保护）。
- **HTTP 与错误映射**：外部 HTTP 调用统一复用 `ctx.http`（`ServerContext` 全局共享的虚拟线程 `HttpClient`）及 `groot.core.http.JdkHttp` 辅助方法；路由错误恢复使用显式的 `response.json[ErrorBody](...)` 与 `recover { ... }` 映射。

## 标准模块骨架

```scala
package groot.foo

import cats.effect.{IO, Resource}
import framework.http.ErrorBody
import framework.model.JsonModel
import framework.rpc.CommandsScope
import framework.rpcDsl.*
import framework.validation.*
import fs2.concurrent.Signal
import groot.{GrootModule, ServerContext}

final case class FooConfig(
    @duration timeout: String = "30s"
) derives JsonModel, Validator

final case class FooFailure(code: String, message: String) extends RuntimeException(message)

object FooModule extends GrootModule[FooService, FooConfig]("foo", FooConfig()):
  override def service(ctx: ServerContext, cfg: Signal[IO, FooConfig]): Resource[IO, FooService] =
    FooService.resource(ctx.kv, cfg.get, Some(ctx.http))

  override def routes(service: FooService): CommandsScope ?=> Unit = commands("foo") {
    description("Short English summary of the foo command group")
    exposeOn(cli, codemode, graaljs)

    val invalid = response.json[ErrorBody](400) { description("Invalid foo parameter") }
    val missing = response.json[ErrorBody](404) { description("Foo resource not found") }
    val upstream = response.json[ErrorBody](502) { description("Foo upstream error") }
    val timedOut = response.json[ErrorBody](504) { description("Foo request timed out") }

    recover { case e: FooFailure =>
      val b = ErrorBody(e.code, e.getMessage)
      e.code match
        case "invalid_foo"   => invalid(b)
        case "foo_not_found" => missing(b)
        case "foo_timeout"   => timedOut(b)
        case _               => upstream(b)
    }

    command[FooStatus]("status") {
      description("Read current foo status")
      handle { service.status }
    }
  }
```

## 操作流程与验收

1. 遵循仓库 worktree 流程创建独立特性分支，禁止直接在主目录修改源码。
2. 在 `server/src/main/scala/groot/<name>/` 编写模块、服务与模型，并在 `server/src/test/scala/groot/<name>/<Name>Suite.scala` 编写覆盖配置校验（`ConfigLoader.parseSection(hocon, <Name>Module.config)`）、OpenAPI 契约与核心逻辑的单测。
3. 执行 `mise run server-test` 确认全量测试与自动发现测试通过。
