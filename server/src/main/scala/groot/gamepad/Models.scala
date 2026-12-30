package groot.gamepad

import framework.model.JsonModel
import framework.validation.*
import groot.core.graaljs.TaskError
import java.util.Locale

enum GamepadButton derives JsonModel:
  case GUIDE, SELECT, START, LB, RB, LT, RT, L3, R3
  case DPAD_UP, DPAD_DOWN, DPAD_LEFT, DPAD_RIGHT
  case A, B, X, Y

object GamepadButton:
  private val aliases: Map[String, GamepadButton] = Map(
    "A" -> A,
    "SOUTH" -> A,
    "BTN_SOUTH" -> A,
    "B" -> B,
    "EAST" -> B,
    "BTN_EAST" -> B,
    "X" -> X,
    "WEST" -> X,
    "BTN_WEST" -> X,
    "Y" -> Y,
    "NORTH" -> Y,
    "BTN_NORTH" -> Y,
    "LB" -> LB,
    "L1" -> LB,
    "TL" -> LB,
    "BTN_TL" -> LB,
    "RB" -> RB,
    "R1" -> RB,
    "TR" -> RB,
    "BTN_TR" -> RB,
    "LT" -> LT,
    "L2" -> LT,
    "TL2" -> LT,
    "BTN_TL2" -> LT,
    "RT" -> RT,
    "R2" -> RT,
    "TR2" -> RT,
    "BTN_TR2" -> RT,
    "SELECT" -> SELECT,
    "BACK" -> SELECT,
    "MINUS" -> SELECT,
    "BTN_SELECT" -> SELECT,
    "START" -> START,
    "PLUS" -> START,
    "BTN_START" -> START,
    "GUIDE" -> GUIDE,
    "HOME" -> GUIDE,
    "MODE" -> GUIDE,
    "BTN_MODE" -> GUIDE,
    "L3" -> L3,
    "THUMBL" -> L3,
    "BTN_THUMBL" -> L3,
    "R3" -> R3,
    "THUMBR" -> R3,
    "BTN_THUMBR" -> R3,
    "DPAD_UP" -> DPAD_UP,
    "UP" -> DPAD_UP,
    "DPAD_DOWN" -> DPAD_DOWN,
    "DOWN" -> DPAD_DOWN,
    "DPAD_LEFT" -> DPAD_LEFT,
    "LEFT" -> DPAD_LEFT,
    "DPAD_RIGHT" -> DPAD_RIGHT,
    "RIGHT" -> DPAD_RIGHT
  )

  def parse(raw: String): Either[String, GamepadButton] =
    val token = Option(raw).map(_.trim.toUpperCase(Locale.ROOT)).getOrElse("")
    aliases.get(token).toRight(
      s"Unknown gamepad button '$raw'; supported: ${values.map(_.toString).mkString(", ")}"
    )

  def normalizeSet(rawButtons: Seq[String]): Either[String, Vector[GamepadButton]] =
    if rawButtons.isEmpty then Left("buttons must contain 1..8 button names")
    else if rawButtons.size > 8 then Left("buttons must contain at most 8 button names")
    else
      val builder = Vector.newBuilder[GamepadButton]
      val iter = rawButtons.iterator
      var err: Option[String] = None
      while iter.hasNext && err.isEmpty do
        parse(iter.next()) match
          case Right(b) => builder += b
          case Left(e)  => err = Some(e)
      err match
        case Some(e) => Left(e)
        case None =>
          val distinctSorted = builder.result().distinct.sortBy(_.ordinal)
          Right(distinctSorted)

enum GamepadLifecycleTrigger derives JsonModel:
  case connect, dock, disconnect

final case class GamepadConfig(
    enabled: Boolean = true,
    @nonBlank inputDir: String = "/dev/input",
    @nonBlank sysClassInputDir: String = "/sys/class/input",
    @nonBlank sysUsbDir: String = "/sys/bus/usb/devices",
    @duration pollInterval: String = "1s",
    @duration defaultCpu: String = "5s",
    @duration defaultTimeout: String = "30s",
    @range(0, 60000) defaultCooldownMs: Int = 400
) derives JsonModel, Validator

final case class GamepadFailure(code: String, message: String) extends RuntimeException(message)

final case class GamepadAddRequest(
    @contract[Option[Vector[String]]](
      _.forall(v => v.nonEmpty && v.size <= 8 && v.forall(s => s != null && Contracts.nonBlank(s))),
      "buttons must contain 1..8 non-blank button names"
    )
    buttons: Option[Vector[String]] = None,
    lifecycle: Option[GamepadLifecycleTrigger] = None,
    @range(0, 15000) holdMs: Int = 0,
    @range(0, 60000) cooldownMs: Option[Int] = None,
    @nonBlank code: String,
    @duration cpu: Option[String] = None,
    @duration timeout: Option[String] = None,
    resource: Option[Map[String, Double]] = None
) derives JsonModel, Validator

private[gamepad] final case class StoredGamepadBinding(
    name: String,
    buttons: Option[Vector[GamepadButton]] = None,
    lifecycle: Option[GamepadLifecycleTrigger] = None,
    holdMs: Int = 0,
    cooldownMs: Int = 400,
    code: String,
    cpu: String,
    timeout: String,
    resource: Map[String, Double] = Map.empty,
    enabled: Boolean = true,
    description: Option[String] = None,
    createdAt: String,
    updatedAt: String
) derives JsonModel:
  def triggerKey: String =
    lifecycle match
      case Some(lc) => s"lifecycle:${lc.toString}"
      case None =>
        val chord = buttons.getOrElse(Vector.empty).map(_.toString).mkString("+")
        val mode = if holdMs > 0 then "hold" else "press"
        s"$mode:$chord"

  def triggerDisplay: String =
    lifecycle match
      case Some(lc) => s"lifecycle:${lc.toString}"
      case None =>
        val chord = buttons.getOrElse(Vector.empty).map(_.toString).mkString("+")
        if holdMs > 0 then s"$chord (hold ${holdMs}ms)" else chord

final case class GamepadDeviceInfo(
    eventName: String,
    path: String,
    name: String
) derives JsonModel

final case class GamepadStatus(
    enabled: Boolean,
    connected: Boolean,
    dockedIdle: Boolean,
    devices: Vector[GamepadDeviceInfo],
    pressedButtons: Vector[String],
    activeBindings: Int,
    totalBindings: Int
) derives JsonModel

final case class GamepadBindingSummary(
    name: String,
    trigger: String,
    buttons: Option[Vector[GamepadButton]] = None,
    lifecycle: Option[GamepadLifecycleTrigger] = None,
    holdMs: Int,
    cooldownMs: Int,
    cpu: String,
    timeout: String,
    resource: Map[String, Double] = Map.empty,
    enabled: Boolean,
    description: Option[String] = None,
    inFlight: Int,
    triggered: Long,
    succeeded: Long,
    failed: Long,
    lastError: Option[TaskError] = None,
    lastTriggeredAt: Option[String] = None,
    createdAt: String,
    updatedAt: String
) derives JsonModel

final case class GamepadBindingInfo(
    name: String,
    trigger: String,
    buttons: Option[Vector[GamepadButton]] = None,
    lifecycle: Option[GamepadLifecycleTrigger] = None,
    holdMs: Int,
    cooldownMs: Int,
    code: String,
    cpu: String,
    timeout: String,
    resource: Map[String, Double] = Map.empty,
    enabled: Boolean,
    description: Option[String] = None,
    inFlight: Int,
    triggered: Long,
    succeeded: Long,
    failed: Long,
    lastError: Option[TaskError] = None,
    lastTriggeredAt: Option[String] = None,
    createdAt: String,
    updatedAt: String
) derives JsonModel
