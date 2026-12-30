package groot.core.graaljs

import cats.effect.IO
import framework.Client
import framework.http.InputLocation
import framework.model.SchemaNode
import framework.runtime.{Application, Endpoint}
import io.circe.{Json, JsonObject}
import java.nio.charset.StandardCharsets.UTF_8
import org.http4s.{Header, Method, Query, Request, Uri}
import org.typelevel.ci.CIString

/** GraalJS calling conventions and bounds over the framework's in-process HTTP API. */
final class GraalCommandSdk private (endpoints: Vector[Endpoint]):
  private val byId = endpoints.map { spec =>
    val names = spec.inputs.map(input => if input.location == InputLocation.Body then "body" else input.name)
    require(names.distinct.size == names.size, s"Duplicate SDK parameter name (including reserved body): ${spec.operationId}")
    spec.operationId -> spec
  }.toMap

  val commands: Vector[String] = byId.keys.toVector.sorted.map { id =>
    require(id.matches("[A-Za-z][A-Za-z0-9_-]*(\\.[A-Za-z][A-Za-z0-9_-]*)*"), s"Invalid SDK operationId: $id")
    id
  }

  private[graaljs] val commandTree: GraalCommandSdk.CommandNode = GraalCommandSdk.buildTree(commands)

  private val alwaysImplicitOptional = Set("cwd", "taskId")

  def call(id: String, input: Json): IO[Json] = call(id, Some(input), Map.empty)

  def call(id: String, input: Option[Json] = None, context: Map[String, String] = Map.empty): IO[Json] = IO.defer {
    val spec = byId.getOrElse(id, throw new IllegalArgumentException(s"Unknown command: $id"))
    val implicitNames = spec.inputs.iterator
      .filter(i => i.location != InputLocation.Body && (context.contains(i.name) || alwaysImplicitOptional.contains(i.name)))
      .map(_.name)
      .toSet
    val explicitInputs = spec.inputs.filterNot(i => i.location != InputLocation.Body && implicitNames.contains(i.name))
    val bodyInput = explicitInputs.find(_.location == InputLocation.Body)
    val bodyOnly = bodyInput.nonEmpty && explicitInputs.size == 1
    val args = if bodyOnly then JsonObject.empty else
      input.fold(JsonObject.empty)(_.asObject.getOrElse(throw new IllegalArgumentException("Command input must be an object")))
    val names = explicitInputs.map(parameter => if parameter.location == InputLocation.Body then "body" else parameter.name).toSet
    require(args.keys.forall(names), s"Unknown parameter for $id")
    val groups = Vector(InputLocation.Path, InputLocation.Query, InputLocation.Header, InputLocation.Cookie).map { location =>
      val declared = spec.inputs.filter(_.location == location)
      val group = JsonObject.fromIterable(declared.flatMap { parameter =>
        val valueOpt =
          if context.contains(parameter.name) then Some(Json.fromString(context(parameter.name)))
          else if implicitNames.contains(parameter.name) then None
          else args(parameter.name).filterNot(v => !parameter.required && v.isNull)
        valueOpt.map(parameter.name -> _)
      })
      declared.foreach { parameter =>
        group(parameter.name).foreach { value =>
          require(matches(parameter.schema, value), s"Invalid type for ${parameter.name}")
        }
      }
      location -> group
    }.toMap
    def scalar(value: Json): String = value.asString.getOrElse(value.noSpaces)
    val path = spec.path.split("/").toVector.filter(_.nonEmpty).map { segment =>
      if segment.startsWith("{") then
        val name = segment.drop(1).dropRight(1)
        val value = scalar(groups(InputLocation.Path)(name).getOrElse(throw new IllegalArgumentException(s"Missing $name")))
        require(value.nonEmpty && value != "." && value != "..", s"Invalid path parameter: $name")
        value
      else segment
    }
    val query = groups(InputLocation.Query).toVector.flatMap { (key, value) =>
      value.asArray.getOrElse(Vector(value)).map(item => key -> Some(scalar(item)))
    }
    val headers = groups(InputLocation.Header).toVector.map { (key, value) =>
      val text = scalar(value)
      require(!text.exists(c => c == '\r' || c == '\n'), s"Invalid header.$key")
      Header.Raw(CIString(key), text)
    }
    val cookies = groups(InputLocation.Cookie).toVector.map { (key, value) =>
      val text = scalar(value)
      require(key.matches("[!#$%&'*+.^_`|~0-9A-Za-z-]+") && text.matches("[\\x21\\x23-\\x2B\\x2D-\\x3A\\x3C-\\x5B\\x5D-\\x7E]*"), s"Invalid cookie.$key")
      s"$key=$text"
    }
    val uri = path.foldLeft(Uri(path = Uri.Path.Root))((uri, segment) => uri.addSegment(segment)).copy(query = Query.fromVector(query))
    val internalHeaders =
      context.get("taskId").map(_.trim).filter(_.nonEmpty).map(t => Header.Raw(CIString("X-Groot-Caller-Task"), t)).toVector ++
        context.get("sessionId").map(_.trim).filter(_.nonEmpty).map(s => Header.Raw(CIString("X-Groot-Session-Id"), s)).toVector
    val allHeaders = headers ++ Option.when(cookies.nonEmpty)(Header.Raw(CIString("Cookie"), cookies.mkString("; "))) ++ internalHeaders
    val base = allHeaders.foldLeft(Request[IO](method = Method.fromString(spec.method).toOption.get, uri = uri)) {
      (request, header) => request.putHeaders(header)
    }
    val body = if bodyOnly then input else bodyInput.flatMap(_ => args("body"))
    val request = body.fold(base) { value =>
      val media = bodyInput.get.bodyMediaType.get
      val text = if media == "text/plain" then value.asString.getOrElse(throw new IllegalArgumentException("body must be a string")) else value.noSpaces
      base.withEntity(text).putHeaders(Header.Raw(CIString("Content-Type"), media))
    }
    spec.httpApp(request).flatMap { response =>
      response.body.take(GraalCommandSdk.maxBytes + 1L).compile.to(Array).flatMap { bytes => IO {
        require(bytes.length <= GraalCommandSdk.maxBytes, "SDK response exceeds 1 MiB")
        val text = new String(bytes, UTF_8)
        val media = response.contentType.map(value => s"${value.mediaType.mainType}/${value.mediaType.subType}").getOrElse("")
        val body = if bytes.isEmpty then Json.Null
          else if media == "application/json" || media.endsWith("+json") then io.circe.parser.parse(text).fold(throw _, identity)
          else Json.fromString(text)
        Json.obj("status" -> Json.fromInt(response.status.code),
          "headers" -> Json.fromFields(response.headers.headers.map(header => header.name.toString.toLowerCase -> Json.fromString(header.value))),
          "body" -> body)
      } }
    }
  }

  private def matches(node: SchemaNode, value: Json): Boolean = node match
    case SchemaNode.Primitive("string", _) => value.isString
    case SchemaNode.Primitive("boolean", _) => value.isBoolean
    case SchemaNode.Primitive("integer", _) => value.asNumber.exists(_.toBigDecimal.exists(_.isWhole))
    case SchemaNode.Primitive("number", _) => value.isNumber
    case SchemaNode.Enumeration(_, _) => value.isString
    case SchemaNode.ArrayOf(element) => value.asArray.exists(_.forall(matches(element(), _)))
    case SchemaNode.Nullable(element) => value.isNull || matches(element(), value)
    case _ => false

object GraalCommandSdk:
  val maxBytes = 1024 * 1024
  val empty: GraalCommandSdk = new GraalCommandSdk(Vector.empty)

  private[graaljs] final case class CommandNode(
      id: Option[String],
      children: Map[String, CommandNode],
      memberKeys: Array[AnyRef]
  )

  private def buildTree(commands: Vector[String]): CommandNode =
    def loop(prefix: Vector[String], paths: Vector[Vector[String]]): CommandNode =
      val children = paths.filter(_.size > prefix.size).groupBy(_(prefix.size)).map { (name, descendants) =>
        name -> loop(prefix :+ name, descendants)
      }
      val id = Option.when(paths.exists(_.size == prefix.size))(prefix.mkString("."))
      CommandNode(id, children, children.keys.toVector.sorted.map(k => k: AnyRef).toArray)
    loop(Vector.empty, commands.map(_.split("\\.").toVector))

  def apply(app: Application): GraalCommandSdk =
    new GraalCommandSdk(app.endpoints.filter(_.exposedOn.contains(Client.graaljs)))

  def apply(app: Application, settings: IO[framework.http.ServerSettings]): GraalCommandSdk =
    new GraalCommandSdk(app.endpointsWith(settings).filter(_.exposedOn.contains(Client.graaljs)))
