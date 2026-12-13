package framework.http

import cats.effect.IO
import framework.Client
import framework.model.Schema
import framework.validation.Validator
import io.circe.Json

enum InputLocation:
  case Path, Query, Header, Cookie, Body

private[framework] enum RawInput:
  case Values(values: Vector[String])
  case Body(value: Option[Json])

private[framework] final case class SchemaConstraint(keyword: String, value: Json)

private[framework] final case class Constraint[A](
    accepts: A => Boolean,
    message: String,
    schema: Option[SchemaConstraint] = None
)

private[framework] final case class InputSpec[A](
    key: InputKey[A],
    name: String,
    location: InputLocation,
    schema: Schema[A],
    description: Option[String],
    required: Boolean,
    default: Option[Json],
    repeated: Boolean,
    constraints: Vector[Constraint[A]],
    decodeRaw: RawInput => Either[String, A],
    bodyMediaType: Option[String] = None,
    logSkip: Boolean = false,
    validator: Validator[A] = Validator.noop[A]
):
  def decode(raw: RawInput): Either[List[FieldError], A] =
    val loc = location.toString.toLowerCase
    decodeRaw(raw).left.map(message => List(FieldError(loc, name, message))).flatMap { value =>
      val issueErrors = validator.validateIssues(value).map { issue =>
        val fieldName =
          if location == InputLocation.Body then (if issue.path.isEmpty then name else issue.path)
          else if issue.path.isEmpty then name
          else s"$name.${issue.path}"
        FieldError(loc, fieldName, issue.message)
      }.toList
      if issueErrors.nonEmpty then Left(issueErrors)
      else
        constraints.find(rule => !rule.accepts(value)) match
          case Some(rule) => Left(List(FieldError(loc, name, rule.message)))
          case None       => Right(value)
    }

private[framework] final case class ResponseSpec(
    key: ResponseKey[?],
    status: Int,
    description: String,
    mediaType: Option[String],
    schema: Option[Schema[?]]
)

private[framework] final case class ResponseContent(mediaType: String, schemas: Vector[Schema[?]])
private[framework] final case class ResponseContract(status: Int, description: String, content: Vector[ResponseContent])

private[framework] final case class EndpointSpec(
    method: String,
    path: PathPattern,
    operationId: String,
    summary: Option[String],
    description: Option[String],
    tags: Vector[String],
    inputs: Vector[InputSpec[?]],
    outputs: Vector[ResponseSpec],
    responses: Vector[ResponseContract],
    exposedOn: Set[Client] = Client.all,
    logSkip: Boolean = false
)

private[framework] final case class BoundEndpoint(spec: EndpointSpec, run: RequestContext => IO[EndpointResult]):
  val inputSlots: Map[InputKey[?], Int] = spec.inputs.zipWithIndex.map((input, slot) => input.key -> slot).toMap
  val outputs: Map[ResponseKey[?], ResponseSpec] = spec.outputs.map(output => output.key -> output).toMap

private[framework] final case class PathPattern(value: String, segments: Vector[String]):
  val parameters: Vector[String] = segments.filter(_.startsWith("{")).map(_.drop(1).dropRight(1))
  val shape: String = segments.map(s => if s.startsWith("{") then "{}" else s).mkString("/", "/", "")
  val priority: String = segments.map(s => if s.startsWith("{") then '0' else '1').mkString

  def matches(actual: Vector[String]): Option[Map[String, String]] =
    if actual.size != segments.size || actual.exists(_.isEmpty) then None
    else
      segments.zip(actual).foldLeft(Option(Map.empty[String, String])) { case (acc, (pattern, value)) =>
        acc.flatMap { params =>
          if pattern.startsWith("{") then Some(params.updated(pattern.drop(1).dropRight(1), value))
          else Option.when(pattern == value)(params)
        }
      }

private[framework] object PathPattern:
  def normalize(value: String): String =
    require(value.startsWith("/"), s"Path must start with '/': $value")
    require(!value.contains("?") && !value.contains("#") && !value.contains("//"), s"Invalid path: $value")
    if value == "/" then value else value.stripSuffix("/")

  def parse(value: String): PathPattern =
    val normalized = normalize(value)
    val segments = if normalized == "/" then Vector.empty else normalized.drop(1).split("/", -1).toVector
    segments.foreach { segment =>
      require(!segment.exists(c => c == '{' || c == '}') || segment.matches("\\{[A-Za-z_][A-Za-z0-9_]*\\}"),
        s"Parameters must occupy a whole path segment: $segment")
    }
    val result = PathPattern(normalized, segments)
    require(result.parameters.distinct.size == result.parameters.size, s"Duplicate path parameter in $value")
    result
