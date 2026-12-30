package framework.runtime

import cats.effect.IO
import framework.Client
import framework.http.*
import framework.model.{JsonModel, Schema, SchemaNode}
import io.circe.{Json, JsonObject}
import org.http4s.Headers

enum DynamicParamKind:
  case StringParam, IntegerParam, NumberParam, BooleanParam, StringListParam, IntegerListParam

final case class DynamicQueryParam(
    name: String,
    kind: DynamicParamKind,
    description: String,
    required: Boolean = false,
    default: Option[Json] = None,
    enumValues: Vector[String] = Vector.empty,
    minimum: Option[BigDecimal] = None,
    maximum: Option[BigDecimal] = None,
    minLength: Option[Int] = None,
    maxLength: Option[Int] = None,
    pattern: Option[String] = None
)

final case class DynamicCommandEndpoint private[framework] (
    val operationId: String,
    private[framework] val bound: BoundEndpoint
)

object DynamicCommandEndpoint:
  private val OperationIdPattern = "^[A-Za-z][A-Za-z0-9_-]*(\\.[A-Za-z][A-Za-z0-9_-]*)+$".r
  private val AllowedErrorStatuses = Vector(400, 401, 403, 404, 409, 413, 422, 429, 502, 503, 504)

  def build(
      operationId: String,
      description: String,
      exposedOn: Set[Client],
      params: Vector[DynamicQueryParam],
      invoke: (JsonObject, Option[String], Headers) => IO[Either[(Int, ErrorBody), Json]]
  ): DynamicCommandEndpoint =
    require(OperationIdPattern.matches(operationId), s"Invalid dynamic command operationId: $operationId")
    require(exposedOn.nonEmpty, s"Dynamic command '$operationId' must be exposed on at least one client")
    val segments = operationId.split("\\.").toVector
    val route = PathPattern.parse(segments.mkString("/", "/", ""))

    val paramEntries: Vector[(DynamicQueryParam, InputKey[Option[Json]], InputSpec[Option[Json]])] =
      params.map { p =>
        val key = new InputKey[Option[Json]]
        val spec = buildInputSpec(operationId, p, key)
        (p, key, spec)
      }

    val cwdKey = new InputKey[Option[String]]
    val cwdSpec = InputSpec[Option[String]](
      key = cwdKey,
      name = "cwd",
      location = InputLocation.Query,
      schema = Schema[Option[String]](() => SchemaNode.Primitive("string", None)),
      description = Some("Caller working directory"),
      required = false,
      default = None,
      repeated = false,
      constraints = Vector.empty,
      decodeRaw = {
        case RawInput.Values(Vector())  => Right(None)
        case RawInput.Values(Vector(v)) => Right(Some(v))
        case RawInput.Values(_)         => Left("Expected a single value")
        case _                          => Left("Expected query parameter")
      }
    )

    val allInputs: Vector[InputSpec[?]] = paramEntries.map(_._3) :+ cwdSpec

    val okKey = new ResponseKey[Json]
    val okSpec = ResponseSpec(okKey, 200, "Dynamic command result", Some("application/json"), Some(JsonModel[Json].schema))
    val errKeys: Map[Int, ResponseKey[ErrorBody]] =
      AllowedErrorStatuses.map(st => st -> new ResponseKey[ErrorBody]).toMap
    val errSpecs: Vector[ResponseSpec] =
      AllowedErrorStatuses.map { st =>
        ResponseSpec(errKeys(st), st, s"Dynamic command error ($st)", Some("application/json"), Some(JsonModel[ErrorBody].schema))
      }
    val outputs: Vector[ResponseSpec] = okSpec +: errSpecs

    val baseResponses: Vector[ResponseContract] = outputs.map { r =>
      ResponseContract(r.status, r.description, Vector(ResponseContent("application/json", Vector(r.schema.get))))
    } :+ ResponseContract(500, "Internal server error", Vector(ResponseContent("application/json", Vector(JsonModel[ErrorBody].schema))))

    val endpointSpec = EndpointSpec(
      method = "GET",
      path = route,
      operationId = operationId,
      summary = None,
      description = Option(description).map(_.trim).filter(_.nonEmpty),
      tags = Vector(segments.head),
      inputs = allInputs,
      outputs = outputs,
      responses = baseResponses,
      exposedOn = exposedOn,
      logSkip = false
    )

    val slotIndex: Map[InputKey[?], Int] = allInputs.zipWithIndex.map((in, idx) => in.key -> idx).toMap
    def readOpt[A](ctx: RequestContext, k: InputKey[A]): A =
      val in = new Input[A](k, null)
      ctx.read(in)

    val bound = BoundEndpoint(
      spec = endpointSpec,
      run = ctx => {
        val fields = paramEntries.flatMap { (p, key, _) =>
          readOpt(ctx, key).map(p.name -> _)
        }
        val argsObj = JsonObject.fromIterable(fields)
        val cwdOpt = readOpt(ctx, cwdKey).map(_.trim).filter(_.nonEmpty)
        invoke(argsObj, cwdOpt, ctx.headers).map {
          case Right(resJson) =>
            new EndpointResult(okKey, Some(ResponseBody.Text(resJson.noSpaces)))
          case Left((rawStatus, errBody)) =>
            val status = if errKeys.contains(rawStatus) then rawStatus else 500
            errKeys.get(status) match
              case Some(ek) =>
                new EndpointResult(ek, Some(ResponseBody.Text(JsonModel[ErrorBody].encoder(errBody).noSpaces)))
              case None =>
                throw new RuntimeException(s"${errBody.code}: ${errBody.message}")
        }
      }
    )
    DynamicCommandEndpoint(operationId, bound)

  private def buildInputSpec(
      opId: String,
      p: DynamicQueryParam,
      key: InputKey[Option[Json]]
  ): InputSpec[Option[Json]] =
    val isRepeated = p.kind == DynamicParamKind.StringListParam || p.kind == DynamicParamKind.IntegerListParam
    val baseNode: SchemaNode = p.kind match
      case DynamicParamKind.StringParam =>
        if p.enumValues.nonEmpty then SchemaNode.Enumeration(s"dyn.$opId.${p.name}", p.enumValues)
        else SchemaNode.Primitive("string", None)
      case DynamicParamKind.IntegerParam =>
        SchemaNode.Primitive("integer", Some("int64"))
      case DynamicParamKind.NumberParam =>
        SchemaNode.Primitive("number", Some("double"))
      case DynamicParamKind.BooleanParam =>
        SchemaNode.Primitive("boolean", None)
      case DynamicParamKind.StringListParam =>
        SchemaNode.ArrayOf(() => SchemaNode.Primitive("string", None))
      case DynamicParamKind.IntegerListParam =>
        SchemaNode.ArrayOf(() => SchemaNode.Primitive("integer", Some("int64")))

    val effectiveRequired = p.required && p.default.isEmpty
    val paramSchema: Schema[Option[Json]] = Schema[Option[Json]](() => baseNode)

    val compiledRegexOpt = p.pattern.map(_.r)
    val constraintsBuf = Vector.newBuilder[Constraint[Option[Json]]]

    p.minimum.foreach { minVal =>
      constraintsBuf += Constraint(
        accepts = _.forall(j => j.asNumber.flatMap(_.toBigDecimal).forall(_ >= minVal)),
        message = s"Must be >= $minVal",
        schema = Some(SchemaConstraint("minimum", Json.fromBigDecimal(minVal)))
      )
    }
    p.maximum.foreach { maxVal =>
      constraintsBuf += Constraint(
        accepts = _.forall(j => j.asNumber.flatMap(_.toBigDecimal).forall(_ <= maxVal)),
        message = s"Must be <= $maxVal",
        schema = Some(SchemaConstraint("maximum", Json.fromBigDecimal(maxVal)))
      )
    }
    p.minLength.foreach { minLen =>
      constraintsBuf += Constraint(
        accepts = _.forall(j => j.asString.forall(s => s.codePointCount(0, s.length) >= minLen)),
        message = s"Length must be >= $minLen",
        schema = Some(SchemaConstraint("minLength", Json.fromInt(minLen)))
      )
    }
    p.maxLength.foreach { maxLen =>
      constraintsBuf += Constraint(
        accepts = _.forall(j => j.asString.forall(s => s.codePointCount(0, s.length) <= maxLen)),
        message = s"Length must be <= $maxLen",
        schema = Some(SchemaConstraint("maxLength", Json.fromInt(maxLen)))
      )
    }
    compiledRegexOpt.foreach { rx =>
      constraintsBuf += Constraint(
        accepts = _.forall(j => j.asString.forall(s => rx.findFirstIn(s).nonEmpty)),
        message = s"Must match pattern '${rx.regex}'",
        schema = Some(SchemaConstraint("pattern", Json.fromString(rx.regex)))
      )
    }
    if p.enumValues.nonEmpty then
      val allowedSet = p.enumValues.toSet
      constraintsBuf += Constraint(
        accepts = _.forall(j => j.asString.forall(allowedSet.contains)),
        message = s"Must be one of: ${p.enumValues.mkString(", ")}",
        schema = None
      )

    def decodeScalar(raw: String): Either[String, Json] = p.kind match
      case DynamicParamKind.StringParam | DynamicParamKind.StringListParam =>
        Right(Json.fromString(raw))
      case DynamicParamKind.IntegerParam | DynamicParamKind.IntegerListParam =>
        raw.trim.toLongOption.map(Json.fromLong).toRight(s"Invalid integer '$raw'")
      case DynamicParamKind.NumberParam =>
        raw.trim.toDoubleOption.filter(_.isFinite).flatMap(Json.fromDouble).toRight(s"Invalid number '$raw'")
      case DynamicParamKind.BooleanParam =>
        raw.trim.toLowerCase(java.util.Locale.ROOT) match
          case "true"  => Right(Json.True)
          case "false" => Right(Json.False)
          case _       => Left(s"Invalid boolean '$raw'; expected true or false")

    val decodeFn: RawInput => Either[String, Option[Json]] = {
      case RawInput.Values(values) =>
        if values.isEmpty then
          p.default match
            case some @ Some(_) => Right(some)
            case None =>
              if effectiveRequired then Left(s"Missing required parameter '${p.name}'")
              else Right(None)
        else if isRepeated then
          val parsed = values.foldLeft[Either[String, Vector[Json]]](Right(Vector.empty)) {
            case (Right(acc), v) => decodeScalar(v).map(acc :+ _)
            case (left, _)       => left
          }
          parsed.map(items => Some(Json.fromValues(items)))
        else if values.size > 1 then
          Left(s"Duplicate query parameter '${p.name}'")
        else
          decodeScalar(values.head).map(Some(_))
      case _ =>
        Left(s"Expected query parameter '${p.name}'")
    }

    InputSpec[Option[Json]](
      key = key,
      name = p.name,
      location = InputLocation.Query,
      schema = paramSchema,
      description = Some(p.description),
      required = effectiveRequired,
      default = p.default,
      repeated = isRepeated,
      constraints = constraintsBuf.result(),
      decodeRaw = decodeFn
    )
