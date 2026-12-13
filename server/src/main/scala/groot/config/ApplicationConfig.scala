package groot.config

import framework.http.ServerConfig
import java.nio.file.Path

final case class ConfigFailure(code: String, message: String) extends RuntimeException(message)

object ApplicationConfig:
  val ServerSection: ConfigSection[ServerConfig] = ConfigSection("server", ServerConfig())

  def resolveConfigFile(home: Path): Path =
    home.resolve("application.conf").toAbsolutePath.normalize()
