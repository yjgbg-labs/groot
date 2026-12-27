package groot.gamescope

import framework.model.JsonModel
import framework.validation.*

object GamescopeValidation:
  val NamePattern = "^[A-Za-z0-9][A-Za-z0-9_.-]{0,63}$"
  def windowClassFor(name: String): String = s"groot-gamescope-$name"

final case class GamescopeConfig(
    @nonBlank binary: String = "/usr/games/gamescope",
    @contract[String](s => !s.contains('\u0000'), "must not contain NUL")
    swaySocketPath: String = "",
    @contract[String](s => !s.contains('\u0000'), "must not contain NUL")
    waylandDisplay: String = "",
    @contract[String](s => !s.contains('\u0000'), "must not contain NUL")
    x11Display: String = "",
    @range(64, 16384) defaultOutputWidth: Int = 1920,
    @range(64, 16384) defaultOutputHeight: Int = 1080,
    @range(0, 600000) defaultHideCursorMs: Int = 1500,
    @range(1, 256) maxInstances: Int = 32,
    @range(8, 2000) maxLogLines: Int = 128,
    @duration stopTimeout: String = "5s"
) derives JsonModel, Validator

final case class GamescopeFailure(code: String, message: String) extends RuntimeException(message)

enum GamescopeScaler derives JsonModel:
  case auto, integer, fit, fill, stretch

enum GamescopeFilter derives JsonModel:
  case linear, nearest, fsr, nis, pixel

enum GamescopeBackend derives JsonModel:
  case sdl, wayland, auto

enum GamescopeSignalAction derives JsonModel:
  case freeze, resume

final case class GamescopeStartRequest(
    @pattern("^[A-Za-z0-9][A-Za-z0-9_.-]{0,63}$")
    name: String,
    @nonBlank command: String,
    @contract[Vector[String]](
      v => v.size <= 256 && v.forall(a => a != null && !a.contains('\u0000')),
      "must contain at most 256 arguments without NUL"
    )
    args: Vector[String] = Vector.empty,
    @nonBlank cwd: Option[String] = None,
    @contract[Map[String, String]](
      m => m.size <= 256 && m.forall { (k, v) =>
        k != null && v != null && k.matches("[A-Za-z_][A-Za-z0-9_]*") && !v.contains('\u0000')
      },
      "env must have <= 256 POSIX variable names without NUL values"
    )
    env: Map[String, String] = Map.empty,
    @range(64, 16384) innerWidth: Option[Int] = None,
    @range(64, 16384) innerHeight: Option[Int] = None,
    @range(64, 16384) outputWidth: Option[Int] = None,
    @range(64, 16384) outputHeight: Option[Int] = None,
    scaler: GamescopeScaler = GamescopeScaler.auto,
    filter: GamescopeFilter = GamescopeFilter.linear,
    @range(0, 20) sharpness: Option[Int] = None,
    @range(1, 1000) fpsLimit: Option[Int] = None,
    @range(1, 1000) unfocusedFpsLimit: Option[Int] = None,
    @range(0, 600000) hideCursorMs: Option[Int] = None,
    exposeWayland: Boolean = false,
    forceFullscreen: Boolean = true,
    borderless: Boolean = true,
    steamIntegration: Boolean = false,
    backend: GamescopeBackend = GamescopeBackend.sdl,
    replace: Boolean = false,
    @range(0, 30000) waitWindowMs: Int = 5000
) derives JsonModel, Validator

final case class GamescopeInstance(
    name: String,
    windowClass: String,
    state: String,
    pid: Option[Long],
    conId: Option[Long],
    startedAt: String,
    endedAt: Option[String],
    exitCode: Option[Int],
    command: String,
    args: Vector[String],
    outputWidth: Int,
    outputHeight: Int,
    innerWidth: Option[Int],
    innerHeight: Option[Int],
    filter: GamescopeFilter,
    backend: GamescopeBackend,
    recentLogs: Option[Vector[String]] = None
) derives JsonModel
