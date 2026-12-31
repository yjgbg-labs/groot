package groot.sway

import cats.effect.{IO, Resource}
import framework.http.ErrorBody
import framework.rpc.CommandsScope
import framework.rpcDsl.*
import framework.validation.Contracts
import groot.{Configured, GrootHome, GrootModule}
import groot.core.config.ConfigRegistry

object SwayModule extends GrootModule[GrootHome, SwayService], Configured["sway", SwayConfig]:
  override def service(home: GrootHome): ConfigRegistry ?=> Resource[IO, SwayService] =
    SwayService.resource(home.path, currentConfig)

  override def routes(service: SwayService): CommandsScope ?=> Unit = commands("sway") {
    description("Direct Sway Wayland/XWayland windows between backstage and stage, arrange fullscreen/split/PiP layouts and capture grim screenshots")
    exposeOn(cli, codemode, graaljs)

    val invalid = response.json[ErrorBody](400) { description("Invalid Sway selector, layout parameter or screenshot option") }
    val missing = response.json[ErrorBody](404) { description("Target window not found in Sway tree") }
    val conflict = response.json[ErrorBody](409) { description("Selector matched multiple windows; disambiguate with con:<conId>") }
    val large = response.json[ErrorBody](413) { description("Screenshot exceeds configured byte limit") }
    val upstream = response.json[ErrorBody](502) { description("Sway IPC command or grim capture failed") }
    val offline = response.json[ErrorBody](503) { description("Sway IPC socket or grim executable unavailable") }
    val timedOut = response.json[ErrorBody](504) { description("Sway IPC request or grim capture timed out") }

    recover { case e: SwayFailure =>
      val b = ErrorBody(e.code, e.getMessage)
      e.code match
        case "invalid_sway"          => invalid(b)
        case "sway_not_found"        => missing(b)
        case "sway_ambiguous_target" => conflict(b)
        case "sway_limit"            => large(b)
        case "sway_offline"          => offline(b)
        case "sway_timeout"          => timedOut(b)
        case _                       => upstream(b)
    }

    command[SwayStatus]("status") {
      description("Inspect Sway connection health, physical outputs, live stage windows and hidden backstage windows")
      val includeRawTree = param[Boolean]("includeRawTree", "Include unmodified Sway GET_TREE JSON payload") { default(false) }
      handle { service.status(includeRawTree.value) }
    }

    command[SwayPresentResult]("present") {
      description("Present one or two windows onto stage in fullscreen, split or PiP mode; target accepts bare window class/app_id (e.g. groot-gamescope-botw, groot-chrome-bilibili) or class:/app:/pid:/con:/mark: selectors")
      val target = param[String]("target", "Window selector: bare class/app_id, class:<name>, app:<name>, pid:<pid>, con:<conId> or mark:<mark>") {
        minLength(1); maxLength(256)
        constraint("Must not be blank or contain NUL")(Contracts.nonBlank)
      }
      val mode = param[PresentMode]("mode", "Stage layout mode: fullscreen, split or pip") { default(PresentMode.fullscreen) }
      val secondaryTarget = param[Option[String]]("secondaryTarget", "Second window selector (required for split; optional background window for pip)") {
        constraint("Must not be blank or contain NUL")(_.forall(Contracts.nonBlank))
      }
      val direction = param[SplitDirection]("direction", "Split orientation when mode=split: horizontal or vertical") {
        default(SplitDirection.horizontal)
      }
      val ratio = param[Double]("ratio", "Primary window share when mode=split (0.1..0.9)") {
        default(0.5d); minimum(0.1d); maximum(0.9d)
      }
      val corner = param[PipCorner]("corner", "Floating corner when mode=pip: top_left, top_right, bottom_left or bottom_right") {
        default(PipCorner.bottom_right)
      }
      val pipWidth = param[Int]("pipWidth", "PiP floating window width in pixels") { default(560); minimum(64); maximum(7680) }
      val pipHeight = param[Int]("pipHeight", "PiP floating window height in pixels") { default(315); minimum(64); maximum(4320) }
      val pipMargin = param[Int]("pipMargin", "PiP margin from output edges in pixels") { default(24); minimum(0); maximum(2000) }
      val replaceStage = param[Boolean]("replaceStage", "Move displaced stage windows back to backstage instead of leaving them on stage") {
        default(true)
      }
      val mark = param[Option[String]]("mark", "Optional Sway mark to attach to the primary window") {
        constraint("Must be 1..128 printable characters")(_.forall(m => Contracts.nonBlank(m) && m.trim.length <= 128 && !m.exists(_.isControl)))
      }
      handle {
        service.present(
          target = target.value,
          mode = mode.value,
          secondaryTarget = secondaryTarget.value,
          direction = direction.value,
          ratio = ratio.value,
          corner = corner.value,
          pipWidth = pipWidth.value,
          pipHeight = pipHeight.value,
          pipMargin = pipMargin.value,
          replaceStage = replaceStage.value,
          mark = mark.value
        )
      }
    }

    command[SwayDismissResult]("dismiss") {
      description("Withdraw a target window (or clear all windows from stage when target is omitted) back to backstage, or close with close=true")
      val target = param[Option[String]]("target", "Optional window selector; omit to clear the entire stage workspace") {
        constraint("Must not be blank or contain NUL")(_.forall(Contracts.nonBlank))
      }
      val close = param[Boolean]("close", "Send Sway kill to close the window instead of parking it in backstage") { default(false) }
      handle { service.dismiss(target.value, close.value) }
    }

    command[SwayScreenshotResult]("screenshot") {
      description("Capture the composited output or a single window's region via grim and save PNG/JPEG on disk")
      val target = param[Option[String]]("target", "Optional window selector to crop to that window's geometry") {
        constraint("Must not be blank or contain NUL")(_.forall(Contracts.nonBlank))
      }
      val output = param[Option[String]]("output", "Optional Sway output name (defaults to sway.defaultOutput when target is omitted)") {
        constraint("Must not be blank or contain NUL")(_.forall(Contracts.nonBlank))
      }
      val format = param[ScreenshotFormat]("format", "Image format: png or jpeg") { default(ScreenshotFormat.png) }
      val quality = param[Int]("quality", "JPEG quality (1..100)") { default(80); minimum(1); maximum(100) }
      val scale = param[Option[Double]]("scale", "Optional output scale factor (0.05..4.0), e.g. 0.5 for lightweight previews") {
        constraint("Must be in 0.05..4.0")(_.forall(s => s.isFinite && s >= 0.05 && s <= 4.0))
      }
      val outputPath = param[Option[String]]("outputPath", "Optional destination file path; defaults to $GROOT_HOME/sway/screenshots/") {
        constraint("Must not be blank or contain NUL")(_.forall(Contracts.nonBlank))
      }
      val includeBase64 = param[Boolean]("includeBase64", "Inline image bytes as Base64 (requires file size <= sway.maxInlineBytes)") {
        default(false)
      }
      handle {
        service.screenshot(
          target = target.value,
          output = output.value,
          format = format.value,
          quality = quality.value,
          scale = scale.value,
          outputPath = outputPath.value,
          includeBase64 = includeBase64.value
        )
      }
    }

    command[Vector[SwayCommandOutcome]]("command") {
      description("Execute a raw sway-ipc RUN_COMMAND statement as an escape hatch for custom compositor actions")
      val cmd = param[String]("command", "Raw Sway command string (e.g. 'output HDMI-A-1 power on')") {
        minLength(1); maxLength(16384)
        constraint("Must not be blank or contain NUL")(Contracts.nonBlank)
      }
      handle { service.command(cmd.value) }
    }
  }
