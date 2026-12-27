package groot.sway

import framework.model.JsonModel
import framework.validation.*
import io.circe.Json

@contract[SwayConfig](
  c => c.stageWorkspace.trim != c.backstageWorkspace.trim,
  "stageWorkspace and backstageWorkspace must differ"
)
final case class SwayConfig(
    @contract[String](s => !s.contains('\u0000'), "must not contain NUL")
    socketPath: String = "",
    @contract[String](s => !s.contains('\u0000'), "must not contain NUL")
    waylandDisplay: String = "",
    @nonBlank defaultOutput: String = "HDMI-A-1",
    @nonBlank stageWorkspace: String = "stage",
    @nonBlank backstageWorkspace: String = "backstage",
    @nonBlank grimBinary: String = "grim",
    @duration timeout: String = "10s",
    @range(65536, 67108864) maxScreenshotBytes: Int = 16777216,
    @range(4096, 8388608) maxInlineBytes: Int = 2097152
) derives JsonModel, Validator

final case class SwayFailure(code: String, message: String) extends RuntimeException(message)

enum PresentMode derives JsonModel:
  case fullscreen, split, pip

enum SplitDirection derives JsonModel:
  case horizontal, vertical

enum PipCorner derives JsonModel:
  case top_left, top_right, bottom_left, bottom_right

enum ScreenshotFormat derives JsonModel:
  case png, jpeg

final case class SwayRect(
    x: Int,
    y: Int,
    width: Int,
    height: Int
) derives JsonModel

final case class SwayOutputMode(
    width: Int,
    height: Int,
    refreshHz: Double
) derives JsonModel

final case class SwayOutput(
    name: String,
    make: String,
    model: String,
    active: Boolean,
    power: Boolean,
    scale: Double,
    currentWorkspace: Option[String],
    rect: SwayRect,
    currentMode: Option[SwayOutputMode]
) derives JsonModel

final case class SwayWindow(
    conId: Long,
    pid: Option[Long],
    windowClass: Option[String],
    appId: Option[String],
    title: String,
    workspace: String,
    output: String,
    floating: Boolean,
    sticky: Boolean,
    fullscreen: Boolean,
    visible: Boolean,
    focused: Boolean,
    marks: Vector[String],
    rect: SwayRect
) derives JsonModel

final case class SwayStatus(
    connected: Boolean,
    healthy: Boolean,
    socketPath: Option[String],
    stageWorkspace: String,
    backstageWorkspace: String,
    outputs: Vector[SwayOutput],
    stageWindows: Vector[SwayWindow],
    backstageWindows: Vector[SwayWindow],
    otherWindows: Vector[SwayWindow],
    rawTree: Option[Json] = None
) derives JsonModel

final case class SwayCommandOutcome(
    success: Boolean,
    parseError: Boolean,
    error: Option[String] = None
) derives JsonModel

final case class SwayPresentResult(
    mode: PresentMode,
    stageWorkspace: String,
    presentedConIds: Vector[Long],
    stageWindows: Vector[SwayWindow]
) derives JsonModel

final case class SwayDismissResult(
    dismissedConIds: Vector[Long],
    closed: Boolean,
    stageWindows: Vector[SwayWindow]
) derives JsonModel

final case class SwayScreenshotResult(
    path: String,
    mimeType: String,
    width: Int,
    height: Int,
    bytes: Long,
    base64: Option[String] = None
) derives JsonModel
