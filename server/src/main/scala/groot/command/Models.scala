package groot.command

import framework.Client
import framework.model.JsonModel
import framework.runtime.{DynamicParamKind, DynamicQueryParam}
import framework.validation.*
import io.circe.Json

final case class CommandConfig(
    enabled: Boolean = true,
    seedBuiltins: Boolean = true,
    @range(1, 1024) maxCommands: Int = 256,
    @range(1, 8) maxCallDepth: Int = 4,
    @duration defaultCpu: String = "5s",
    @duration defaultTimeout: String = "60s"
) derives JsonModel, Validator

final case class CommandFailure(code: String, message: String) extends RuntimeException(message)

enum CommandParamType derives JsonModel:
  case string, integer, number, boolean, string_list, integer_list

  private[command] def toDynamicKind: DynamicParamKind = this match
    case CommandParamType.string       => DynamicParamKind.StringParam
    case CommandParamType.integer      => DynamicParamKind.IntegerParam
    case CommandParamType.number       => DynamicParamKind.NumberParam
    case CommandParamType.boolean      => DynamicParamKind.BooleanParam
    case CommandParamType.string_list  => DynamicParamKind.StringListParam
    case CommandParamType.integer_list => DynamicParamKind.IntegerListParam

@contract[CommandParamSpec](
  p =>
    p.minimum.zip(p.maximum).forall(_ <= _) &&
      p.minLength.zip(p.maxLength).forall(_ <= _) &&
      p.minLength.forall(_ >= 0) &&
      p.maxLength.forall(_ >= 1) &&
      p.pattern.forall(rx => rx.nonEmpty && scala.util.Try(rx.r).isSuccess) &&
      (p.enumValues.isEmpty || (p.paramType == CommandParamType.string && p.enumValues.forall(Contracts.nonBlank))),
  "Invalid parameter bounds, regex pattern, or enumValues (enumValues requires paramType='string')"
)
final case class CommandParamSpec(
    @pattern("^[A-Za-z][A-Za-z0-9_]{0,63}$")
    @contract[String](
      s => !CommandParamSpec.ReservedNames.contains(s),
      "Parameter name must not be a reserved keyword (body, help, cwd, sessionId, taskId)"
    )
    name: String,
    paramType: CommandParamType = CommandParamType.string,
    @nonBlank description: String,
    required: Boolean = false,
    default: Option[Json] = None,
    enumValues: Vector[String] = Vector.empty,
    minimum: Option[Double] = None,
    maximum: Option[Double] = None,
    minLength: Option[Int] = None,
    maxLength: Option[Int] = None,
    pattern: Option[String] = None
) derives JsonModel, Validator:
  private[command] def toDynamicQueryParam: Either[String, DynamicQueryParam] =
    val defaultOk = default.forall(d => CommandParamSpec.matchesDefault(paramType, enumValues, d))
    if !defaultOk then Left(s"Parameter '$name' default value does not match paramType '$paramType'")
    else
      Right(
        DynamicQueryParam(
          name = name,
          kind = paramType.toDynamicKind,
          description = description.trim,
          required = required,
          default = default,
          enumValues = enumValues.distinct,
          minimum = minimum.map(BigDecimal(_)),
          maximum = maximum.map(BigDecimal(_)),
          minLength = minLength,
          maxLength = maxLength,
          pattern = pattern
        )
      )

object CommandParamSpec:
  val ReservedNames: Set[String] = Set("body", "help", "cwd", "sessionId", "taskId")

  def matchesDefault(tpe: CommandParamType, enums: Vector[String], v: Json): Boolean =
    tpe match
      case CommandParamType.string       => v.asString.exists(s => enums.isEmpty || enums.contains(s))
      case CommandParamType.integer      => v.asNumber.exists(_.toLong.isDefined)
      case CommandParamType.number       => v.isNumber
      case CommandParamType.boolean      => v.isBoolean
      case CommandParamType.string_list  => v.asArray.exists(_.forall(_.isString))
      case CommandParamType.integer_list => v.asArray.exists(_.forall(_.asNumber.exists(_.toLong.isDefined)))

@contract[CommandAddRequest](
  r =>
    r.params.size <= 32 &&
      r.params.map(_.name).distinct.size == r.params.size &&
      r.exposeOn.nonEmpty &&
      r.exposeOn.forall(CommandAddRequest.AllowedClients.contains) &&
      r.resource.forall { case (k, v) => Contracts.nonBlank(k) && v.isFinite && v >= 0d },
  "params must contain <= 32 unique names, exposeOn must be a non-empty subset of [cli, codemode, graaljs], and resource values must be non-negative"
)
final case class CommandAddRequest(
    @nonBlank @contract[String](_.length <= 512, "description must not exceed 512 characters") description: String,
    @nonBlank @contract[String](_.length <= 256, "groupDescription must not exceed 256 characters") groupDescription: Option[String] = None,
    params: Vector[CommandParamSpec] = Vector.empty,
    @nonBlank code: String,
    exposeOn: Vector[String] = Vector("cli", "codemode", "graaljs"),
    @duration cpu: Option[String] = None,
    @duration timeout: Option[String] = None,
    resource: Map[String, Double] = Map.empty
) derives JsonModel, Validator

object CommandAddRequest:
  val AllowedClients: Set[String] = Set("cli", "codemode", "graaljs")

  def parseClients(names: Vector[String]): Set[Client] =
    names.flatMap {
      case "cli"      => Some(Client.cli)
      case "codemode" => Some(Client.codemode)
      case "graaljs"  => Some(Client.graaljs)
      case _          => None
    }.toSet

final case class CommandSummary(
    id: String,
    enabled: Boolean,
    builtin: Boolean,
    modified: Boolean,
    description: String,
    groupDescription: Option[String] = None,
    paramCount: Int,
    exposeOn: Vector[String],
    cpu: String,
    timeout: String,
    updatedAt: String,
    invocations: Long,
    failures: Long,
    lastError: Option[String] = None
) derives JsonModel

final case class CommandInfo(
    id: String,
    enabled: Boolean,
    builtin: Boolean,
    modified: Boolean,
    description: String,
    groupDescription: Option[String] = None,
    params: Vector[CommandParamSpec],
    code: String,
    exposeOn: Vector[String],
    cpu: String,
    timeout: String,
    resource: Map[String, Double],
    updatedAt: String,
    invocations: Long,
    failures: Long,
    lastError: Option[String] = None
) derives JsonModel

// --- KV Persistence (command:state) ---

private[command] final case class StoredCommandDef(
    id: String,
    enabled: Boolean = true,
    builtin: Boolean = false,
    modified: Boolean = false,
    description: String,
    groupDescription: Option[String] = None,
    params: Vector[CommandParamSpec] = Vector.empty,
    code: String,
    exposeOn: Vector[String] = Vector("cli", "codemode", "graaljs"),
    cpu: String = "5s",
    timeout: String = "60s",
    resource: Map[String, Double] = Map.empty,
    updatedAt: String
) derives JsonModel

private[command] final case class StoredCommandState(
    commands: Vector[StoredCommandDef] = Vector.empty,
    removedBuiltins: Vector[String] = Vector.empty
) derives JsonModel
