package groot.core.config

import framework.http.ServerConfig
import java.nio.file.Path

final case class ConfigFailure(code: String, message: String) extends RuntimeException(message)

object ApplicationConfig:
  val ServerSection: ConfigSection[ServerConfig] = ConfigSection("server", ServerConfig())

  def defaultHome: Path = Path.of(
    sys.env.getOrElse(
      "GROOT_HOME",
      Path.of(sys.env.getOrElse("XDG_CONFIG_HOME", Path.of(sys.props("user.home"), ".config").toString), "groot").toString
    )
  )

  def resolveConfigFile(home: Path): Path =
    home.resolve("application.conf").toAbsolutePath.normalize()
