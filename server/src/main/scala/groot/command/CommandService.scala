package groot.command

import cats.effect.{IO, Ref, Resource}
import cats.effect.std.Mutex
import cats.syntax.all.*
import framework.http.ErrorBody
import framework.runtime.{DynamicCommandEndpoint, DynamicQueryParam}
import fs2.concurrent.Signal
import groot.DynamicOverlayRegistry
import groot.core.graaljs.{GraalManager, JavaScript, TaskError}
import groot.core.kv.KvService
import io.circe.{Json, JsonObject}
import io.circe.parser.parse as parseJson
import java.nio.charset.StandardCharsets.UTF_8
import java.time.Instant
import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.atomic.{AtomicLong, AtomicReference}
import org.graalvm.polyglot.Source
import org.http4s.Headers
import org.typelevel.ci.CIString

final class CommandService private (
    kv: KvService,
    graaljs: GraalManager,
    overlay: DynamicOverlayRegistry,
    configSignal: Signal[IO, CommandConfig],
    stateRef: Ref[IO, StoredCommandState],
    compiledRef: Ref[IO, Map[String, CommandService.CompiledCommand]],
    taskDepths: ConcurrentHashMap[String, Int],
    mutex: Mutex[IO]
):
  import CommandService.*

  def list(includeDisabled: Boolean = true): IO[Vector[CommandSummary]] =
    for
      st <- stateRef.get
      compiled <- compiledRef.get
    yield st.commands
      .filter(c => includeDisabled || c.enabled)
      .sortBy(_.id)
      .map(d => toSummary(d, compiled.get(d.id)))

  def get(rawId: String): IO[CommandInfo] =
    val id = Option(rawId).map(_.trim).getOrElse("")
    for
      st <- stateRef.get
      compiled <- compiledRef.get
      found <- IO.fromOption(st.commands.find(_.id == id))(
        CommandFailure("command_not_found", s"Dynamic command '$id' not found")
      )
    yield toInfo(found, compiled.get(id))

  def add(rawId: String, enabled: Boolean, req: CommandAddRequest): IO[CommandInfo] =
    val id = Option(rawId).map(_.trim).getOrElse("")
    for
      _ <- validateOperationId(id)
      _ <-
        if req.code.getBytes(UTF_8).length > JavaScript.maxSourceBytes then
          IO.raiseError(CommandFailure("command_limit", "JavaScript source exceeds 1 MiB"))
        else IO.unit
      _ <- graaljs.validateResources(req.resource, Some(s"command '$id'")).adaptError {
        case e: Throwable => CommandFailure("invalid_command", e.getMessage)
      }
      dynParams <- IO.fromEither(
        req.params.traverse(_.toDynamicQueryParam).left.map(msg => CommandFailure("invalid_command", msg))
      )
      source <- IO(JavaScript.functionSource(req.code, List("args"), s"command/$id.js", cached = true)).adaptError {
        case e: Throwable => CommandFailure("invalid_command", s"Invalid JavaScript code: ${e.getMessage}")
      }
      cfg <- configSignal.get
      now <- IO.realTimeInstant
      info <- mutex.lock.surround {
        for
          st <- stateRef.get
          existingOpt = st.commands.find(_.id == id)
          _ <-
            if existingOpt.isEmpty && st.commands.size >= cfg.maxCommands then
              IO.raiseError(CommandFailure("invalid_command", s"Maximum dynamic commands (${cfg.maxCommands}) reached"))
            else IO.unit
          isBuiltin = existingOpt.exists(_.builtin) || BuiltinIds.contains(id)
          stored = StoredCommandDef(
            id = id,
            enabled = enabled,
            builtin = isBuiltin,
            modified = true,
            description = req.description.trim,
            groupDescription = req.groupDescription.map(_.trim).filter(_.nonEmpty),
            params = req.params,
            code = req.code,
            exposeOn = req.exposeOn.distinct,
            cpu = req.cpu.getOrElse(cfg.defaultCpu),
            timeout = req.timeout.getOrElse(cfg.defaultTimeout),
            resource = req.resource,
            updatedAt = now.toString
          )
          nextCommands = st.commands.filterNot(_.id == id) :+ stored
          nextState = st.copy(
            commands = nextCommands.sortBy(_.id),
            removedBuiltins = st.removedBuiltins.filterNot(_ == id)
          )
          prevCompiled <- compiledRef.get
          freshCompiled = CompiledCommand(
            definition = stored,
            source = source,
            dynParams = dynParams,
            invocations = prevCompiled.get(id).map(_.invocations).getOrElse(new AtomicLong(0L)),
            failures = prevCompiled.get(id).map(_.failures).getOrElse(new AtomicLong(0L)),
            lastError = prevCompiled.get(id).map(_.lastError).getOrElse(new AtomicReference[Option[String]](None))
          )
          nextMap = prevCompiled.updated(id, freshCompiled)
          _ <- kv.putJson(StateKey, nextState)
          _ <- stateRef.set(nextState) *> compiledRef.set(nextMap)
          _ <- publishActiveEndpoints(nextState, nextMap, cfg.enabled)
        yield toInfo(stored, Some(freshCompiled))
      }
    yield info

  def remove(rawId: String): IO[Unit] =
    val id = Option(rawId).map(_.trim).getOrElse("")
    mutex.lock.surround {
      for
        st <- stateRef.get
        _ <- IO.raiseWhen(!st.commands.exists(_.id == id))(
          CommandFailure("command_not_found", s"Dynamic command '$id' not found")
        )
        nextRemoved =
          if BuiltinIds.contains(id) && !st.removedBuiltins.contains(id) then st.removedBuiltins :+ id
          else st.removedBuiltins
        nextState = st.copy(
          commands = st.commands.filterNot(_.id == id),
          removedBuiltins = nextRemoved
        )
        prevCompiled <- compiledRef.get
        nextMap = prevCompiled - id
        cfg <- configSignal.get
        _ <- kv.putJson(StateKey, nextState)
        _ <- stateRef.set(nextState) *> compiledRef.set(nextMap)
        _ <- publishActiveEndpoints(nextState, nextMap, cfg.enabled)
      yield ()
    }

  def reset(targetIdOpt: Option[String]): IO[Vector[CommandSummary]] =
    val cleanOpt = targetIdOpt.map(_.trim).filter(_.nonEmpty)
    cleanOpt match
      case Some(id) if !BuiltinIds.contains(id) =>
        IO.raiseError(CommandFailure("command_not_found", s"'$id' is not a built-in command (built-ins: ${BuiltinIds.toVector.sorted.mkString(", ")})"))
      case _ =>
        mutex.lock.surround {
          for
            now <- IO.realTimeInstant
            defaults = BuiltinCommands.all(now.toString)
            toRestore = cleanOpt.fold(defaults)(id => defaults.filter(_.id == id))
            restoreIds = toRestore.map(_.id).toSet
            st <- stateRef.get
            kept = st.commands.filterNot(c => restoreIds.contains(c.id))
            nextCommands = (kept ++ toRestore).sortBy(_.id)
            nextState = st.copy(
              commands = nextCommands,
              removedBuiltins = st.removedBuiltins.filterNot(restoreIds.contains)
            )
            prevCompiled <- compiledRef.get
            restoredCompiled <- IO(toRestore.flatMap(compileStored(_).toOption).map(c => c.definition.id -> c).toMap)
            nextMap = (prevCompiled -- restoreIds) ++ restoredCompiled
            cfg <- configSignal.get
            _ <- kv.putJson(StateKey, nextState)
            _ <- stateRef.set(nextState) *> compiledRef.set(nextMap)
            _ <- publishActiveEndpoints(nextState, nextMap, cfg.enabled)
          yield nextState.commands.map(d => toSummary(d, nextMap.get(d.id)))
        }

  private def validateOperationId(id: String): IO[Unit] =
    if !OperationIdRegex.matches(id) then
      IO.raiseError(
        CommandFailure("invalid_command", s"Invalid command id '$id': expected '<namespace>.<name>' (e.g. 'tv.watch' or 'bilibili.play')")
      )
    else
      val segments = id.split("\\.").toVector
      val topNs = segments.head
      val pathShape = segments.mkString("/", "/", "")
      if ReservedTopNamespaces.contains(topNs) then
        IO.raiseError(CommandFailure("command_conflict", s"Namespace '$topNs' is reserved by Groot core"))
      else if overlay.staticOperationIds.contains(id) || overlay.staticPathShapes.contains(pathShape) then
        IO.raiseError(CommandFailure("command_conflict", s"Command '$id' conflicts with an existing compiled Groot command"))
      else IO.unit

  private[command] def publishActiveEndpoints(
      st: StoredCommandState,
      compiledMap: Map[String, CompiledCommand],
      moduleEnabled: Boolean
  ): IO[Unit] =
    if !moduleEnabled then overlay.publish(Vector.empty, Map.empty)
    else
      val endpoints = st.commands.filter(_.enabled).flatMap { d =>
        compiledMap.get(d.id).map { comp =>
          DynamicCommandEndpoint.build(
            operationId = d.id,
            description = d.description,
            exposedOn = CommandAddRequest.parseClients(d.exposeOn),
            params = comp.dynParams,
            invoke = (argsObj, cwdOpt, headers) => executeDynamic(comp, argsObj, cwdOpt, headers)
          )
        }
      }
      val groupDescs = st.commands
        .filter(_.enabled)
        .flatMap(d => d.groupDescription.map(gd => d.id.takeWhile(_ != '.') -> gd))
        .toMap
      overlay.publish(endpoints, groupDescs)

  private def executeDynamic(
      comp: CompiledCommand,
      argsObj: JsonObject,
      cwdOpt: Option[String],
      headers: Headers
  ): IO[Either[(Int, ErrorBody), Json]] =
    val d = comp.definition
    val callerTaskOpt = headers.get(CIString("X-Groot-Caller-Task")).map(_.head.value.trim).filter(_.nonEmpty)
    val sessionOpt = headers.get(CIString("X-Groot-Session-Id")).map(_.head.value.trim).filter(_.nonEmpty)
    val callerDepth = callerTaskOpt.flatMap(tid => Option(taskDepths.get(tid))).getOrElse(0)
    configSignal.get.flatMap { cfg =>
      if callerDepth >= cfg.maxCallDepth then
        IO.pure(
          Left(
            400 -> ErrorBody(
              "command_recursion_limit",
              s"Dynamic command '${d.id}' exceeded maximum nested call depth (${cfg.maxCallDepth})"
            )
          )
        )
      else
        val ctx = List(
          "cwd" -> cwdOpt,
          "sessionId" -> sessionOpt,
          "parentTaskId" -> callerTaskOpt
        ).collect { case (k, Some(v)) if v.nonEmpty => k -> v }.toMap
        val _ = comp.invocations.incrementAndGet()
        (for
          submitted <- graaljs.submit(
            source = comp.source,
            cpu = d.cpu,
            timeout = d.timeout,
            context = ctx,
            resource = d.resource,
            args = List(Json.fromJsonObject(argsObj))
          )
          _ <- IO(taskDepths.put(submitted.id, callerDepth + 1))
          res <- graaljs.result(submitted.id, wait = true).guarantee(IO { val _ = taskDepths.remove(submitted.id) })
        yield
          if res.state == "succeeded" then
            Right(res.result.getOrElse(Json.Null))
          else
            val err = res.error.getOrElse(TaskError(res.state, s"Command '${d.id}' ended in state '${res.state}'"))
            val (status, body) = classifyTaskError(err)
            val _ = comp.failures.incrementAndGet()
            comp.lastError.set(Some(s"${body.code}: ${body.message}".take(300)))
            Left(status -> body)
        ).handleError { e =>
          val _ = comp.failures.incrementAndGet()
          val msg = Option(e.getMessage).getOrElse(e.getClass.getSimpleName)
          comp.lastError.set(Some(msg.take(300)))
          Left(503 -> ErrorBody("command_unavailable", msg))
        }
    }

object CommandService:
  val StateKey = "command:state"
  private val OperationIdRegex = "^[A-Za-z][A-Za-z0-9_-]*(\\.[A-Za-z][A-Za-z0-9_-]*)+$".r
  private val ReservedTopNamespaces = Set("command", "graaljs", "health")
  private val BuiltinIds = Set(BuiltinCommands.BilibiliPlayId, BuiltinCommands.QishuiPlayId)

  private val TaggedErrorRe = "(?s)^(?:Error:\\s*)?\\[(\\d{3}):([A-Za-z0-9_.-]+)\\]\\s*([^\\r\\n]+).*".r
  private val ApiErrorRe = "(?s)^(?:ApiError:\\s*)?[A-Za-z0-9_.-]+:\\s*HTTP\\s+(\\d{3})\\r?\\n(\\{[^\\r\\n]*\\}).*".r

  private[command] final case class CompiledCommand(
      definition: StoredCommandDef,
      source: Source,
      dynParams: Vector[DynamicQueryParam],
      invocations: AtomicLong = new AtomicLong(0L),
      failures: AtomicLong = new AtomicLong(0L),
      lastError: AtomicReference[Option[String]] = new AtomicReference(None)
  )

  def resource(
      kv: KvService,
      graaljs: GraalManager,
      overlay: DynamicOverlayRegistry,
      configSignal: Signal[IO, CommandConfig]
  ): Resource[IO, CommandService] =
    for
      mutex <- Resource.eval(Mutex[IO])
      initCfg <- Resource.eval(configSignal.get)
      now <- Resource.eval(IO.realTimeInstant)
      loadedOpt <- Resource.eval(kv.decodeJson[StoredCommandState](StateKey).map(_.flatMap(_.toOption)).handleError(_ => None))
      initialState <- Resource.eval {
        val base = loadedOpt.getOrElse(StoredCommandState())
        if !initCfg.seedBuiltins then IO.pure(base)
        else
          val factory = BuiltinCommands.all(now.toString)
          val factoryById = factory.map(f => f.id -> f).toMap
          // Refresh unmodified built-ins to latest factory code while keeping user-modified ones intact
          val refreshedExisting = base.commands.map { c =>
            if c.builtin && !c.modified then factoryById.getOrElse(c.id, c)
            else c
          }
          val existingIds = refreshedExisting.map(_.id).toSet
          val removedSet = base.removedBuiltins.toSet
          val missingBuiltins = factory.filter(f => !existingIds.contains(f.id) && !removedSet.contains(f.id))
          val merged = base.copy(commands = (refreshedExisting ++ missingBuiltins).sortBy(_.id))
          if merged != base then kv.putJson(StateKey, merged).attempt.as(merged)
          else IO.pure(merged)
      }
      initCompiled <- Resource.eval(IO {
        initialState.commands.flatMap { d =>
          compileStored(d) match
            case Right(c) => Some(d.id -> c)
            case Left(err) =>
              scribe.warn(s"Skipping invalid stored dynamic command '${d.id}': $err")
              None
        }.toMap
      })
      stateRef <- Resource.eval(Ref.of[IO, StoredCommandState](initialState))
      compiledRef <- Resource.eval(Ref.of[IO, Map[String, CompiledCommand]](initCompiled))
      svc = new CommandService(
        kv = kv,
        graaljs = graaljs,
        overlay = overlay,
        configSignal = configSignal,
        stateRef = stateRef,
        compiledRef = compiledRef,
        taskDepths = new ConcurrentHashMap[String, Int](),
        mutex = mutex
      )
      _ <- Resource.eval(svc.publishActiveEndpoints(initialState, initCompiled, initCfg.enabled))
      _ <- configSignal.map(_.enabled).discrete.changes
        .evalMap { en =>
          (stateRef.get, compiledRef.get).tupled.flatMap((st, mp) => svc.publishActiveEndpoints(st, mp, en))
        }
        .compile
        .drain
        .background
    yield svc

  private def compileStored(d: StoredCommandDef): Either[String, CompiledCommand] =
    for
      dynParams <- d.params.traverse(_.toDynamicQueryParam)
      src <- scala.util.Try(JavaScript.functionSource(d.code, List("args"), s"command/${d.id}.js", cached = true)).toEither.left.map(_.getMessage)
    yield CompiledCommand(definition = d, source = src, dynParams = dynParams)

  private[command] def classifyTaskError(err: TaskError): (Int, ErrorBody) =
    err.code match
      case "timeout" =>
        504 -> ErrorBody("command_timeout", err.message)
      case "cpu_limit" | "memory_limit" | "resource_limit" =>
        429 -> ErrorBody(err.code, err.message)
      case "cancelled" | "interrupted" =>
        503 -> ErrorBody(err.code, err.message)
      case _ =>
        val raw = Option(err.message).getOrElse("").trim
        raw match
          case TaggedErrorRe(statusStr, code, msg) =>
            val st = statusStr.toIntOption.getOrElse(400)
            st -> ErrorBody(code, msg.trim)
          case ApiErrorRe(statusStr, jsonLine) =>
            val st = statusStr.toIntOption.getOrElse(502)
            val parsedOpt = parseJson(jsonLine).toOption
            val code = parsedOpt.flatMap(_.hcursor.get[String]("code").toOption).getOrElse("upstream_error")
            val msg = parsedOpt.flatMap(_.hcursor.get[String]("message").toOption).getOrElse(jsonLine)
            st -> ErrorBody(code, msg)
          case _ =>
            val firstLine = raw.linesIterator.nextOption().map(_.stripPrefix("Error: ").trim).filter(_.nonEmpty).getOrElse("Dynamic command failed")
            502 -> ErrorBody("command_script_error", firstLine)

  private def toSummary(d: StoredCommandDef, compOpt: Option[CompiledCommand]): CommandSummary =
    CommandSummary(
      id = d.id,
      enabled = d.enabled,
      builtin = d.builtin,
      modified = d.modified,
      description = d.description,
      groupDescription = d.groupDescription,
      paramCount = d.params.size,
      exposeOn = d.exposeOn,
      cpu = d.cpu,
      timeout = d.timeout,
      updatedAt = d.updatedAt,
      invocations = compOpt.map(_.invocations.get()).getOrElse(0L),
      failures = compOpt.map(_.failures.get()).getOrElse(0L),
      lastError = compOpt.flatMap(c => c.lastError.get())
    )

  private def toInfo(d: StoredCommandDef, compOpt: Option[CompiledCommand]): CommandInfo =
    CommandInfo(
      id = d.id,
      enabled = d.enabled,
      builtin = d.builtin,
      modified = d.modified,
      description = d.description,
      groupDescription = d.groupDescription,
      params = d.params,
      code = d.code,
      exposeOn = d.exposeOn,
      cpu = d.cpu,
      timeout = d.timeout,
      resource = d.resource,
      updatedAt = d.updatedAt,
      invocations = compOpt.map(_.invocations.get()).getOrElse(0L),
      failures = compOpt.map(_.failures.get()).getOrElse(0L),
      lastError = compOpt.flatMap(c => c.lastError.get())
    )
