package groot.core.shell

import framework.model.JsonModel
import framework.validation.*
import groot.core.config.ConfigSection
import java.nio.file.{InvalidPathException, Path}

enum ShellKind derives JsonModel:
  case bash, zsh, powershell

@contract[ShellEnvironment](
  env => env.target.nonEmpty || env.shell == ShellKind.bash,
  "Local environments use Bash; Zsh and PowerShell require an SSH target"
)
case class ShellEnvironment(
    @contract[String](
      s => s != null && s.trim.nonEmpty && !s.contains('\u0000') && s.codePointCount(0, s.length) <= 128,
      "Environment name must be nonblank, without NUL bytes, and at most 128 characters"
    )
    name: String,
    shell: ShellKind = ShellKind.bash,
    @contract[String](
      t => t.nonEmpty && !t.startsWith("-") && !t.exists(c => c.isWhitespace || c == '\u0000'),
      "Invalid SSH target"
    )
    target: Option[String] = None,
    @contract[String](
      s => Contracts.isDuration(s) && Contracts.parseDuration(s).toMillis >= 1000L,
      "SSH idle timeout must be a duration of at least 1s"
    )
    idle: String = "5m"
) derives JsonModel, Validator

case class ShellRequest(
    @nonBlank env: String,
    @contract[String](
      s => s != null && s.stripPrefix("\uFEFF").trim.nonEmpty && !s.contains('\u0000'),
      "script must be nonblank and contain no NUL"
    )
    script: String,
    @duration timeout: String = "30s",
    @contract[String](
      c => {
        try c.nonEmpty && !c.contains('\u0000') && Path.of(c).isAbsolute
        catch case _: InvalidPathException => false
      },
      "cwd must be an absolute path without NUL"
    )
    cwd: Option[String] = None
) derives JsonModel, Validator

case class ShellResult(exitCode: Int, stdout: String, stderr: String) derives JsonModel
private[shell] case class ShellRegistry(version: Int, environments: Vector[ShellEnvironment]) derives JsonModel
private[groot] case class ShellFailure(code: String, message: String) extends RuntimeException(message)

final case class ShellConfig(
    @positive maxScriptBytes: Int = 64 * 1024,
    @positive maxOutputBytes: Int = 64 * 1024,
    @nonBlank sshExecutable: String = "/usr/bin/ssh"
) derives JsonModel, Validator

object ShellConfig:
  val Section: ConfigSection[ShellConfig] = ConfigSection("shell", ShellConfig())
