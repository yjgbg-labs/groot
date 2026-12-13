package groot.shell

import cats.effect.{IO, Resource}
import framework.rpc.CommandsScope
import framework.rpcDsl.*
import fs2.concurrent.Signal
import groot.core.shell.*
import groot.{GrootModule, ServerContext}

object ShellModule extends GrootModule[ShellService, ShellConfig](ShellConfig.Section):
  override def service(ctx: ServerContext, cfg: Signal[IO, ShellConfig]): Resource[IO, ShellService] =
    Resource.pure(ctx.shell)

  override def routes(service: ShellService): CommandsScope ?=> Unit = commands("shell") {
    description("Run scripts in named local Bash or SSH Bash, macOS Zsh and Windows PowerShell environments")
    exposeOn(cli, codemode, graaljs)
    errorResponses(
      400 -> "Invalid environment, script, cwd or timeout",
      404 -> "Environment not found",
      409 -> "Environment already exists",
      413 -> "Script or output exceeds 64 KiB",
      500 -> "Could not access the registry or start a local process",
      502 -> "Could not establish or operate the SSH connection",
      504 -> "Shell execution exceeded its deadline"
    ) {
      case e: ShellFailure          => (statusByCode(e.code, 400), e.code, e.getMessage)
      case e: java.io.IOException   => (500, "shell_io", e.getMessage)
    }
    command[ShellResult]("execute") {
      description("Execute a script in a registered environment; return exitCode/stdout/stderr; cancellation cleans up the invocation")
      val request = body[ShellRequest]("Environment name and script (up to 64 KiB UTF-8); timeout defaults to 30s; cwd is supported for local Bash only") { logSkip() }
      handle { service.execute(request.value) }
    }
    commands("env") {
      description("Persist named shell environments; SSH targets use the service user's SSH config, keys and known_hosts")
      command[Vector[ShellEnvironment]]("list") {
        description("List registered shell environments, sorted by name")
        handle { service.list }
      }
      command[ShellEnvironment]("add") {
        description("Register a new environment; omit target for local Bash, or set an SSH target for Bash, macOS Zsh or Windows PowerShell")
        val environment = body[ShellEnvironment]("Unique name, shell type, optional SSH target and idle connection timeout (default 5m)")
        handle { service.add(environment.value) }
      }
      command[Unit]("delete") {
        description("Remove an environment; existing executions finish before its SSH resources are released")
        val name = param[String]("name", "Environment name") { minLength(1); maxLength(128) }
        handle { service.delete(name.value) }
      }
    }
  }
