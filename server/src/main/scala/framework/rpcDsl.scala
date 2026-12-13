package framework

import cats.effect.IO
import framework.http.{AppScope, DescriptionScope, EndpointScope, ResponseScope, RoutesScope}
import framework.rpc.{Command, CommandGroup, CommandScope, CommandsScope, Metadata}
import framework.runtime.Application

object rpcDsl:
  export framework.Client
  export framework.Client.{cli, codemode, graaljs}
  export framework.model.JsonModel
  export framework.rpc.{PlainText, Shell, SSE, SuccessResponse}
  export framework.http.{ErrorBody, ParamCodec, RequestContext, EndpointResult, Handler, Input, Output}
  export httpDsl.{server, host, port, maxBodyBytes, openapi, endpoint, info, title, version,
    cors, allowOrigins, allowMethods, allowHeaders, exposeHeaders, allowCredentials, maxAge, accessLog, logSkip,
    default, constraint, minimum, maximum, minLength, maxLength, pattern, value}

  private def group(scope: CommandsScope): CommandGroup = scope match
    case group: CommandGroup => group
    case _ => throw new IllegalArgumentException("Declare commands inside httpApp or a commands block")

  def httpApp(init: (AppScope, CommandsScope) ?=> Unit): Application =
    httpDsl.httpApp {
      val app = summon[AppScope]
      val metadata = new Metadata
      httpDsl.routes {
        init(using app, new CommandGroup(summon[RoutesScope], Vector.empty, Vector.empty, metadata))
      }
      app.extensions("x-rpc") = () => metadata.freeze()
    }

  def commands(name: String)(init: CommandsScope ?=> Unit)(using scope: CommandsScope): Unit =
    require(name.matches("[A-Za-z][A-Za-z0-9_-]*"), s"Invalid commands name: $name")
    val parent = group(scope)
    val names = parent.namespace :+ name
    val child = new CommandGroup(parent.routes, names, parent.ancestors :+ parent.http, parent.metadata)
    init(using child)

  def command[A](name: String)(init: CommandScope[A] ?=> Unit)(using scope: CommandsScope, success: SuccessResponse[A]): Unit =
    require(name.matches("[A-Za-z][A-Za-z0-9_-]*"), s"Invalid command name: $name")
    val parent = group(scope)
    val names = parent.namespace :+ name
    val ancestors = parent.ancestors :+ parent.http
    // Choose the method when the HTTP declaration freezes, including late inherited bodies.
    httpDsl.register(http => if (ancestors :+ http).exists(_.hasBody) then "POST" else "GET", names.mkString("/", "/", ""), ancestors) {
      val http = summon[EndpointScope]
      httpDsl.operationId(names.mkString("."))
      init(using new Command(http, success.declare(http)))
    }(using parent.routes)

  def param[A](using codec: ParamCodec[A], scope: CommandsScope)(name: String, description: String): Input[A] =
    httpDsl.query[A](using codec, scope.http)(name) { httpDsl.description(description) }

  object body:
    def apply[A](using model: JsonModel[A], scope: CommandsScope)(description: String): Input[A] =
      httpDsl.body.json[A](using model, scope.http).apply { httpDsl.description(description) }

    def text(description: String)(using scope: CommandsScope): Input[String] =
      httpDsl.body.text(using scope.http).apply { httpDsl.description(description) }

  def description(value: String)(using scope: CommandsScope | DescriptionScope): Unit = scope match
    case commands: CommandsScope => httpDsl.description(value)(using commands.http)
    case description: DescriptionScope => httpDsl.description(value)(using description)

  /** Ancestor declarations are upper bounds; a child may further narrow exposure. */
  def exposeOn(first: Client, rest: Client*)(using scope: CommandsScope): Unit =
    scope.http.gate.check()
    require(scope.http.exposureValue.isEmpty, "Duplicate exposeOn declaration")
    val clients = (first +: rest).toSet
    require(clients.subsetOf(Client.all), "Invalid exposure client")
    scope.http.exposureValue = Some(clients)

  object response:
    def json[A](status: Int)(init: ResponseScope ?=> Unit)(using model: JsonModel[A], scope: CommandsScope): Output[A] =
      httpDsl.response.json[A](status)(init)(using model, scope.http)

    def text(status: Int)(init: ResponseScope ?=> Unit)(using scope: CommandsScope): Output[String] =
      httpDsl.response.text(status)(init)(using scope.http)

    def empty(status: Int)(init: ResponseScope ?=> Unit)(using scope: CommandsScope): Output[Unit] =
      httpDsl.response.empty(status)(init)(using scope.http)

  def middleware(wrap: Handler => Handler)(using scope: CommandsScope): Unit =
    httpDsl.middleware(wrap)(using scope.http)

  def recover(handler: RequestContext ?=> PartialFunction[Throwable, EndpointResult])(using scope: CommandsScope): Unit =
    middleware { next => next.recover(handler) }

  def statusByCode(code: String, defaultStatus: Int = 502): Int =
    if code.startsWith("invalid_") || code.endsWith("_config_invalid") then 400
    else if code.endsWith("_unauthenticated") || code.endsWith("_unauthorized") then 401
    else if code.endsWith("_forbidden") then 403
    else if code.endsWith("_not_found") then 404
    else if code.endsWith("_conflict") || code.endsWith("_exists") || code.endsWith("_offline") ||
      code.endsWith("_stopped") || code.endsWith("_stale_ref")
    then 409
    else if code.endsWith("_limit") then 413
    else if code.endsWith("_validation") then 422
    else if code.endsWith("_rate_limited") || code.endsWith("_busy") then 429
    else if code == "delivery_error" || code.endsWith("_ssh") then 502
    else if code.endsWith("_unavailable") || code.endsWith("_closed") then 503
    else if code.endsWith("_timeout") then 504
    else defaultStatus

  def errorResponses(specs: (Int, String)*)(
      pf: PartialFunction[Throwable, (Int, String, String)]
  )(using scope: CommandsScope): Unit =
    val outputs = specs.map { (status, desc) =>
      status -> response.json[ErrorBody](status) { description(desc) }
    }.toMap
    recover {
      case err if pf.isDefinedAt(err) =>
        val (status, code, msg) = pf(err)
        val out = outputs.getOrElse(
          status,
          throw new IllegalStateException(s"Undeclared HTTP error status $status for code '$code'")
        )
        out(ErrorBody(code, msg))
    }

  def handle[A](using scope: CommandScope[A])(logic: RequestContext ?=> IO[A]): Unit =
    httpDsl.handle(using scope.http) { logic.map(value => scope.success(value)) }
