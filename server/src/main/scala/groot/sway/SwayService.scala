package groot.sway

import cats.effect.{IO, Resource}
import cats.syntax.all.*
import framework.validation.Contracts
import io.circe.Json
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.time.Instant
import java.util.{Base64, Locale, UUID}
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*
import scala.util.Using

final class SwayService(
    grootHome: Path,
    config: IO[SwayConfig]
):
  import SwayService.*

  private def requireSocket(cfg: SwayConfig): IO[Path] = IO.blocking {
    SwayIpc.discoverSocket(cfg.socketPath) match
      case Some(p) if Files.exists(p) => p
      case Some(p) => throw SwayFailure("sway_offline", s"Sway socket does not exist: $p")
      case None    => throw SwayFailure("sway_offline", "No Sway IPC socket found; ensure sway is running or configure sway.socketPath")
  }

  def status(includeRawTree: Boolean = false): IO[SwayStatus] = config.flatMap { cfg =>
    val timeout = Contracts.parseDuration(cfg.timeout)
    val stageWs = cfg.stageWorkspace.trim
    val backstageWs = cfg.backstageWorkspace.trim
    IO.blocking(SwayIpc.discoverSocket(cfg.socketPath)).flatMap {
      case None =>
        IO.pure(SwayStatus(false, false, None, stageWs, backstageWs, Vector.empty, Vector.empty, Vector.empty, Vector.empty, None))
      case Some(sock) =>
        (for
          outputsJson <- SwayIpc.request(sock, SwayIpc.MsgGetOutputs, "", timeout)
          treeJson <- SwayIpc.request(sock, SwayIpc.MsgGetTree, "", timeout)
        yield
          val outputs = SwayIpc.parseOutputs(outputsJson)
          val allWindows = SwayIpc.parseTreeWindows(treeJson)
          val wantOut = cfg.defaultOutput.trim
          val healthy = outputs.exists { o =>
            o.active && o.rect.width > 0 && o.rect.height > 0 && (wantOut == "*" || o.name == wantOut)
          }
          val (stageWins, rest) = allWindows.partition(w => isStageWindow(w, stageWs, outputs))
          val (backstageWins, otherWins) = rest.partition(_.workspace == backstageWs)
          SwayStatus(
            connected = true,
            healthy = healthy,
            socketPath = Some(sock.toString),
            stageWorkspace = stageWs,
            backstageWorkspace = backstageWs,
            outputs = outputs,
            stageWindows = stageWins,
            backstageWindows = backstageWins,
            otherWindows = otherWins,
            rawTree = Option.when(includeRawTree)(treeJson)
          )
        ).recover {
          case _: SwayFailure =>
            SwayStatus(false, false, Some(sock.toString), stageWs, backstageWs, Vector.empty, Vector.empty, Vector.empty, Vector.empty, None)
        }
    }
  }

  def command(rawCommand: String): IO[Vector[SwayCommandOutcome]] =
    if !Contracts.nonBlank(rawCommand) then
      IO.raiseError(SwayFailure("invalid_sway", "command must not be blank or contain NUL"))
    else
      for
        cfg <- config
        sock <- requireSocket(cfg)
        timeout = Contracts.parseDuration(cfg.timeout)
        json <- SwayIpc.request(sock, SwayIpc.MsgRunCommand, rawCommand, timeout)
        outcomes = parseCommandOutcomes(json)
        _ <- outcomes.find(!_.success) match
          case Some(failed) =>
            IO.raiseError(SwayFailure("sway_ipc_error", s"Sway command failed: ${failed.error.getOrElse("parse error")}"))
          case None => IO.unit
      yield outcomes

  private def runChecked(sock: Path, cmd: String, timeout: FiniteDuration): IO[Unit] =
    SwayIpc.request(sock, SwayIpc.MsgRunCommand, cmd, timeout).flatMap { json =>
      val outcomes = parseCommandOutcomes(json)
      outcomes.find(!_.success) match
        case Some(failed) =>
          IO.raiseError(SwayFailure("sway_ipc_error", s"Sway command failed (${failed.error.getOrElse("unknown error")}): $cmd"))
        case None => IO.unit
    }

  def present(
      target: String,
      mode: PresentMode = PresentMode.fullscreen,
      secondaryTarget: Option[String] = None,
      direction: SplitDirection = SplitDirection.horizontal,
      ratio: Double = 0.5,
      corner: PipCorner = PipCorner.bottom_right,
      pipWidth: Int = 560,
      pipHeight: Int = 315,
      pipMargin: Int = 24,
      replaceStage: Boolean = true,
      mark: Option[String] = None
  ): IO[SwayPresentResult] =
    for
      _ <- IO {
        if !ratio.isFinite || ratio < 0.1 || ratio > 0.9 then
          throw SwayFailure("invalid_sway", "ratio must be between 0.1 and 0.9")
        if pipWidth < 64 || pipWidth > 7680 || pipHeight < 64 || pipHeight > 4320 then
          throw SwayFailure("invalid_sway", "pipWidth/pipHeight out of bounds")
        if pipMargin < 0 || pipMargin > 2000 then
          throw SwayFailure("invalid_sway", "pipMargin must be between 0 and 2000")
        mark.foreach(validateMark)
        mode match
          case PresentMode.fullscreen if secondaryTarget.exists(_.trim.nonEmpty) =>
            throw SwayFailure("invalid_sway", "secondaryTarget is only supported in split or pip mode")
          case PresentMode.split if secondaryTarget.forall(_.trim.isEmpty) =>
            throw SwayFailure("invalid_sway", "secondaryTarget is required when mode=split")
          case _ => ()
      }
      cfg <- config
      sock <- requireSocket(cfg)
      timeout = Contracts.parseDuration(cfg.timeout)
      outputsJson <- SwayIpc.request(sock, SwayIpc.MsgGetOutputs, "", timeout)
      treeJson <- SwayIpc.request(sock, SwayIpc.MsgGetTree, "", timeout)
      outputs = SwayIpc.parseOutputs(outputsJson)
      windows = SwayIpc.parseTreeWindows(treeJson)
      primary <- IO.fromEither(resolveTarget(target, windows))
      secondaryOpt <- secondaryTarget.map(_.trim).filter(_.nonEmpty).traverse(st => IO.fromEither(resolveTarget(st, windows)))
      _ <- IO {
        if secondaryOpt.exists(_.conId == primary.conId) then
          throw SwayFailure("invalid_sway", "target and secondaryTarget resolved to the same window")
      }
      stageWs = cfg.stageWorkspace.trim
      backstageWs = cfg.backstageWorkspace.trim
      outRect = selectOutputRect(outputs, cfg.defaultOutput.trim)
      currentStage = windows.filter(w => isStageWindow(w, stageWs, outputs))
      markClause = mark.map(_.trim).filter(_.nonEmpty).map(m => s"[con_id=${primary.conId}] mark --add ${swayQuote(m)}").toVector
      presentedIds = mode match
        case PresentMode.fullscreen => Vector(primary.conId)
        case PresentMode.split      => Vector(primary.conId, secondaryOpt.get.conId)
        case PresentMode.pip        => secondaryOpt.map(_.conId).toVector :+ primary.conId
      evictClauses =
        if !replaceStage then Vector.empty
        else
          mode match
            case PresentMode.fullscreen | PresentMode.split =>
              val keep = presentedIds.toSet
              currentStage.filterNot(w => keep.contains(w.conId)).map(w => moveBackstageCmd(w.conId, backstageWs))
            case PresentMode.pip =>
              secondaryOpt match
                case Some(sec) =>
                  val keep = Set(primary.conId, sec.conId)
                  currentStage.filterNot(w => keep.contains(w.conId) || (w.floating && w.sticky)).map(w => moveBackstageCmd(w.conId, backstageWs))
                case None => Vector.empty
      layoutClauses = mode match
        case PresentMode.fullscreen =>
          Vector(
            s"[con_id=${primary.conId}] fullscreen disable, sticky disable, floating disable, move container to workspace ${swayQuote(stageWs)}",
            s"workspace ${swayQuote(stageWs)}",
            s"[con_id=${primary.conId}] fullscreen enable, focus"
          )
        case PresentMode.split =>
          val sec = secondaryOpt.get
          val splitCmd = if direction == SplitDirection.horizontal then "splith" else "splitv"
          val axis = if direction == SplitDirection.horizontal then "width" else "height"
          val pct = math.max(10, math.min(90, math.round(ratio * 100).toInt))
          Vector(
            s"[con_id=${primary.conId}] fullscreen disable, sticky disable, floating disable, move container to workspace ${swayQuote(stageWs)}",
            s"[con_id=${sec.conId}] fullscreen disable, sticky disable, floating disable, move container to workspace ${swayQuote(stageWs)}",
            s"workspace ${swayQuote(stageWs)}",
            s"[con_id=${primary.conId}] focus, $splitCmd, layout $splitCmd",
            s"[con_id=${primary.conId}] resize set $axis $pct ppt"
          )
        case PresentMode.pip =>
          val bgSetup = secondaryOpt match
            case Some(sec) =>
              Vector(s"[con_id=${sec.conId}] fullscreen disable, sticky disable, floating disable, move container to workspace ${swayQuote(stageWs)}")
            case None =>
              // Compositor-fullscreen containers cover floating layers in Sway; un-fullscreen tiled background windows so borderless stage stays 100% visible under PiP.
              currentStage.filter(w => w.conId != primary.conId && w.fullscreen).map(w => s"[con_id=${w.conId}] fullscreen disable")
          val (px, py) = pipPosition(outRect, corner, pipWidth, pipHeight, pipMargin)
          bgSetup ++ Vector(
            s"[con_id=${primary.conId}] fullscreen disable, move container to workspace ${swayQuote(stageWs)}, floating enable, sticky enable, resize set width $pipWidth px height $pipHeight px, move absolute position $px px $py px",
            s"workspace ${swayQuote(stageWs)}",
            s"[con_id=${primary.conId}] focus"
          )
      allClauses = evictClauses ++ markClause ++ layoutClauses
      _ <- allClauses.traverse_(clause => runChecked(sock, clause, timeout))
      afterTree <- SwayIpc.request(sock, SwayIpc.MsgGetTree, "", timeout)
      afterStage = SwayIpc.parseTreeWindows(afterTree).filter(w => isStageWindow(w, stageWs, outputs))
    yield SwayPresentResult(mode, stageWs, presentedIds, afterStage)

  def dismiss(target: Option[String] = None, close: Boolean = false): IO[SwayDismissResult] =
    for
      cfg <- config
      sock <- requireSocket(cfg)
      timeout = Contracts.parseDuration(cfg.timeout)
      outputsJson <- SwayIpc.request(sock, SwayIpc.MsgGetOutputs, "", timeout)
      treeJson <- SwayIpc.request(sock, SwayIpc.MsgGetTree, "", timeout)
      outputs = SwayIpc.parseOutputs(outputsJson)
      windows = SwayIpc.parseTreeWindows(treeJson)
      stageWs = cfg.stageWorkspace.trim
      backstageWs = cfg.backstageWorkspace.trim
      targets <- target.map(_.trim).filter(_.nonEmpty) match
        case Some(sel) => IO.fromEither(resolveTarget(sel, windows)).map(Vector(_))
        case None      => IO.pure(windows.filter(w => isStageWindow(w, stageWs, outputs)))
      clauses = targets.map { w =>
        if close then s"[con_id=${w.conId}] kill"
        else moveBackstageCmd(w.conId, backstageWs)
      }
      _ <- clauses.traverse_(c => runChecked(sock, c, timeout))
      _ <- if targets.nonEmpty then runChecked(sock, s"workspace ${swayQuote(stageWs)}", timeout) else IO.unit
      afterTree <- SwayIpc.request(sock, SwayIpc.MsgGetTree, "", timeout)
      afterStage = SwayIpc.parseTreeWindows(afterTree).filter(w => isStageWindow(w, stageWs, outputs))
    yield SwayDismissResult(targets.map(_.conId), close, afterStage)

  def screenshot(
      target: Option[String] = None,
      output: Option[String] = None,
      format: ScreenshotFormat = ScreenshotFormat.png,
      quality: Int = 80,
      scale: Option[Double] = None,
      outputPath: Option[String] = None,
      includeBase64: Boolean = false
  ): IO[SwayScreenshotResult] =
    for
      _ <- IO {
        if quality < 1 || quality > 100 then
          throw SwayFailure("invalid_sway", "quality must be between 1 and 100")
        scale.foreach { s =>
          if !s.isFinite || s <= 0.05 || s > 4.0 then
            throw SwayFailure("invalid_sway", "scale must be between 0.05 and 4.0")
        }
        outputPath.foreach { p =>
          if !Contracts.nonBlank(p) then throw SwayFailure("invalid_sway", "outputPath must not be blank or contain NUL")
        }
      }
      cfg <- config
      sock <- requireSocket(cfg)
      timeout = Contracts.parseDuration(cfg.timeout)
      geometryOpt <- target.map(_.trim).filter(_.nonEmpty) match
        case None => IO.pure(None)
        case Some(sel) =>
          SwayIpc.request(sock, SwayIpc.MsgGetTree, "", timeout).flatMap { tree =>
            IO.fromEither(resolveTarget(sel, SwayIpc.parseTreeWindows(tree))).flatMap { win =>
              if win.rect.width <= 0 || win.rect.height <= 0 then
                IO.raiseError(SwayFailure("sway_ipc_error", s"Window con:${win.conId} has empty geometry (${win.rect.width}x${win.rect.height})"))
              else IO.pure(Some(s"${win.rect.x},${win.rect.y} ${win.rect.width}x${win.rect.height}"))
            }
          }
      ext = if format == ScreenshotFormat.png then "png" else "jpg"
      mime = if format == ScreenshotFormat.png then "image/png" else "image/jpeg"
      dest <- IO.blocking {
        val path = outputPath.map(_.trim).filter(_.nonEmpty) match
          case Some(custom) =>
            val p = Path.of(custom)
            (if p.isAbsolute then p else grootHome.resolve(p)).toAbsolutePath.normalize()
          case None =>
            val dir = grootHome.resolve("sway").resolve("screenshots")
            Files.createDirectories(dir)
            dir.resolve(s"sway-${Instant.now().toEpochMilli}-${UUID.randomUUID().toString.take(8)}.$ext").toAbsolutePath.normalize()
        Option(destParent(path)).foreach(Files.createDirectories(_))
        path
      }
      args = buildGrimArgs(cfg, geometryOpt, output, format, quality, scale, dest)
      _ <- runGrim(cfg, sock, args, timeout)
      result <- IO.blocking {
        if !Files.isRegularFile(dest) then
          throw SwayFailure("sway_ipc_error", s"grim exited 0 but did not write $dest")
        val size = Files.size(dest)
        if size > cfg.maxScreenshotBytes then
          throw SwayFailure("sway_limit", s"Screenshot size ($size B) exceeds maxScreenshotBytes (${cfg.maxScreenshotBytes} B)")
        if includeBase64 && size > cfg.maxInlineBytes then
          throw SwayFailure("sway_limit", s"Screenshot size ($size B) exceeds maxInlineBytes (${cfg.maxInlineBytes} B) for includeBase64")
        val bytes = Files.readAllBytes(dest)
        val (w, h) = parseImageDimensions(bytes, format)
        val b64 = Option.when(includeBase64)(Base64.getEncoder.encodeToString(bytes))
        SwayScreenshotResult(dest.toString, mime, w, h, size, b64)
      }
    yield result

  private def runGrim(cfg: SwayConfig, sock: Path, args: Vector[String], timeout: FiniteDuration): IO[Unit] =
    Resource.make(IO.blocking {
      val pb = new ProcessBuilder(args.asJava).redirectErrorStream(true)
      SwayIpc.resolveWaylandDisplay(cfg.waylandDisplay, Some(sock)).foreach { (rtOpt, wl) =>
        pb.environment().put("WAYLAND_DISPLAY", wl)
        rtOpt.foreach(rt => pb.environment().put("XDG_RUNTIME_DIR", rt.toString))
      }
      try pb.start()
      catch
        case e: java.io.IOException =>
          throw SwayFailure("sway_offline", s"Could not execute grim binary '${cfg.grimBinary}': ${e.getMessage}")
    })(p => IO.blocking(if p.isAlive then p.destroyForcibly())).use { proc =>
      IO.blocking {
        proc.getOutputStream.close()
        val output = new String(proc.getInputStream.readAllBytes(), UTF_8).trim
        val code = proc.waitFor()
        if code != 0 then
          throw SwayFailure("sway_ipc_error", s"grim failed (exit $code)${if output.nonEmpty then s": $output" else ""}")
      }.timeoutTo(timeout, IO.raiseError(SwayFailure("sway_timeout", s"grim timed out after $timeout")))
    }

object SwayService:
  def resource(grootHome: Path, config: IO[SwayConfig]): Resource[IO, SwayService] =
    Resource.pure(new SwayService(grootHome, config))

  private def destParent(p: Path): Path = p.getParent

  private def isStageWindow(w: SwayWindow, stageWs: String, outputs: Vector[SwayOutput]): Boolean =
    val activeWorkspaces = outputs.filter(_.active).flatMap(_.currentWorkspace).toSet
    val onActiveWorkspace = if activeWorkspaces.nonEmpty then activeWorkspaces.contains(w.workspace) else w.workspace == stageWs
    onActiveWorkspace || (w.floating && w.sticky && w.output != "__i3")

  private def moveBackstageCmd(conId: Long, backstageWs: String): String =
    s"[con_id=$conId] fullscreen disable, sticky disable, floating disable, move container to workspace ${swayQuote(backstageWs)}"

  private def swayQuote(s: String): String =
    "\"" + s.replace("\\", "\\\\").replace("\"", "\\\"") + "\""

  private def validateMark(m: String): Unit =
    val t = m.trim
    if t.isEmpty || t.length > 128 || t.contains('\u0000') || t.exists(_.isControl) then
      throw SwayFailure("invalid_sway", "mark must be 1..128 printable characters")

  private def selectOutputRect(outputs: Vector[SwayOutput], wantOutput: String): SwayRect =
    outputs
      .find(o => o.active && (wantOutput == "*" || o.name == wantOutput))
      .orElse(outputs.find(_.active))
      .map(_.rect)
      .filter(r => r.width > 0 && r.height > 0)
      .getOrElse(SwayRect(0, 0, 1920, 1080))

  private[sway] def pipPosition(out: SwayRect, corner: PipCorner, w: Int, h: Int, margin: Int): (Int, Int) =
    val rightX = out.x + math.max(0, out.width - w - margin)
    val leftX = out.x + math.min(margin, math.max(0, out.width - w))
    val bottomY = out.y + math.max(0, out.height - h - margin)
    val topY = out.y + math.min(margin, math.max(0, out.height - h))
    corner match
      case PipCorner.top_left     => (leftX, topY)
      case PipCorner.top_right    => (rightX, topY)
      case PipCorner.bottom_left  => (leftX, bottomY)
      case PipCorner.bottom_right => (rightX, bottomY)

  private def parseCommandOutcomes(json: Json): Vector[SwayCommandOutcome] =
    json.asArray.getOrElse(Vector.empty).map { item =>
      val c = item.hcursor
      SwayCommandOutcome(
        success = c.get[Boolean]("success").getOrElse(false),
        parseError = c.get[Boolean]("parse_error").getOrElse(false),
        error = c.get[String]("error").toOption.filter(_.nonEmpty)
      )
    }

  private def descendantPids(rootPid: Long): Set[Long] =
    val handleOpt = ProcessHandle.of(rootPid)
    if handleOpt.isPresent then
      val h = handleOpt.get()
      val desc = Using.resource(h.descendants())(_.iterator().asScala.map(_.pid()).toSet)
      desc + rootPid
    else Set(rootPid)

  /** Resolve a window selector:
    * - `con:<id>` or numeric `<id>` -> exact Sway container ID
    * - `pid:<pid>` -> window owned by `pid` or any of its descendant processes
    * - `mark:<mark>` -> window carrying the exact Sway mark
    * - `class:<name>`, `app:<name>`, or bare `<name>` -> case-insensitive match against `windowClass` or `appId`
    */
  def resolveTarget(rawTarget: String, windows: Vector[SwayWindow]): Either[SwayFailure, SwayWindow] =
    if rawTarget == null || !Contracts.nonBlank(rawTarget) then
      Left(SwayFailure("invalid_sway", "target must not be blank or contain NUL"))
    else
      val trimmed = rawTarget.trim
      def matchClassOrApp(name: String): Either[SwayFailure, Vector[SwayWindow]] =
        if name.isEmpty then Left(SwayFailure("invalid_sway", s"Empty selector value in '$trimmed'"))
        else
          val needle = name.toLowerCase(Locale.ROOT)
          Right(windows.filter { w =>
            w.windowClass.exists(_.toLowerCase(Locale.ROOT) == needle) ||
            w.appId.exists(_.toLowerCase(Locale.ROOT) == needle)
          })

      val matchedEither: Either[SwayFailure, Vector[SwayWindow]] =
        if trimmed.forall(_.isDigit) then
          trimmed.toLongOption match
            case Some(id) => Right(windows.filter(_.conId == id))
            case None     => Left(SwayFailure("invalid_sway", s"Invalid container ID '$trimmed'"))
        else
          val colon = trimmed.indexOf(':')
          if colon < 0 then matchClassOrApp(trimmed)
          else
            val prefix = trimmed.substring(0, colon).toLowerCase(Locale.ROOT)
            val rest = trimmed.substring(colon + 1).trim
            prefix match
              case "con" =>
                rest.toLongOption match
                  case Some(id) if id > 0 => Right(windows.filter(_.conId == id))
                  case _                  => Left(SwayFailure("invalid_sway", s"Invalid con:<id> selector '$trimmed'"))
              case "pid" =>
                rest.toLongOption match
                  case Some(pid) if pid > 0 =>
                    val pids = descendantPids(pid)
                    Right(windows.filter(_.pid.exists(pids.contains)))
                  case _ => Left(SwayFailure("invalid_sway", s"Invalid pid:<pid> selector '$trimmed'"))
              case "mark" =>
                if rest.isEmpty then Left(SwayFailure("invalid_sway", s"Invalid mark:<name> selector '$trimmed'"))
                else Right(windows.filter(_.marks.contains(rest)))
              case "class" | "app" =>
                matchClassOrApp(rest)
              case other =>
                Left(SwayFailure("invalid_sway", s"Unknown target selector prefix '$other:' (expected class:, app:, con:, pid: or mark:)"))

      matchedEither.flatMap {
        case Vector(single) => Right(single)
        case Vector()       => Left(SwayFailure("sway_not_found", s"No Sway window matched target '$trimmed'"))
        case many =>
          val summary = many
            .map(w => s"con:${w.conId} (class=${w.windowClass.orElse(w.appId).getOrElse("-")}, title=${w.title})")
            .mkString(", ")
          Left(SwayFailure("sway_ambiguous_target", s"Target '$trimmed' matched ${many.size} windows [$summary]; disambiguate with con:<conId>"))
      }

  private def buildGrimArgs(
      cfg: SwayConfig,
      geometryOpt: Option[String],
      outputOpt: Option[String],
      format: ScreenshotFormat,
      quality: Int,
      scaleOpt: Option[Double],
      dest: Path
  ): Vector[String] =
    val b = Vector.newBuilder[String]
    b += cfg.grimBinary.trim
    geometryOpt match
      case Some(g) =>
        b += "-g"
        b += g
      case None =>
        val out = outputOpt.map(_.trim).filter(_.nonEmpty).getOrElse(cfg.defaultOutput.trim)
        if out.nonEmpty && out != "*" then
          b += "-o"
          b += out
    scaleOpt.foreach { s =>
      b += "-s"
      b += s.toString
    }
    format match
      case ScreenshotFormat.png =>
        b += "-t"
        b += "png"
      case ScreenshotFormat.jpeg =>
        b += "-t"
        b += "jpeg"
        b += "-q"
        b += quality.toString
    b += dest.toString
    b.result()

  private[sway] def parseImageDimensions(bytes: Array[Byte], format: ScreenshotFormat): (Int, Int) =
    def u8(i: Int): Int = bytes(i) & 0xff
    def u16be(i: Int): Int = (u8(i) << 8) | u8(i + 1)
    def u32be(i: Int): Int = (u8(i) << 24) | (u8(i + 1) << 16) | (u8(i + 2) << 8) | u8(i + 3)
    format match
      case ScreenshotFormat.png =>
        val pngMagic = Array[Byte](137.toByte, 'P', 'N', 'G', '\r', '\n', 26, '\n')
        if bytes.length >= 24 && java.util.Arrays.equals(bytes.slice(0, 8), pngMagic) then
          (u32be(16), u32be(20))
        else (0, 0)
      case ScreenshotFormat.jpeg =>
        if bytes.length < 4 || u8(0) != 0xff || u8(1) != 0xd8 then (0, 0)
        else
          var idx = 2
          var found: Option[(Int, Int)] = None
          val sofMarkers = Set(0xc0, 0xc1, 0xc2, 0xc3, 0xc5, 0xc6, 0xc7, 0xc9, 0xca, 0xcb, 0xcd, 0xce, 0xcf)
          while idx + 4 < bytes.length && found.isEmpty do
            if u8(idx) != 0xff then idx += 1
            else
              while idx < bytes.length && u8(idx) == 0xff do idx += 1
              if idx < bytes.length then
                val marker = u8(idx)
                idx += 1
                if marker == 0xd9 || marker == 0xda then idx = bytes.length
                else if (marker >= 0xd0 && marker <= 0xd7) || marker == 0x01 then ()
                else if idx + 2 <= bytes.length then
                  val segLen = u16be(idx)
                  if sofMarkers.contains(marker) && idx + 7 <= bytes.length then
                    val h = u16be(idx + 3)
                    val w = u16be(idx + 5)
                    found = Some((w, h))
                  else if segLen >= 2 then idx += segLen
                  else idx = bytes.length
          found.getOrElse((0, 0))
