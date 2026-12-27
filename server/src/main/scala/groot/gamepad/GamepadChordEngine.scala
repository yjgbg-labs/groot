package groot.gamepad

import java.nio.{ByteBuffer, ByteOrder}

/** Pure, lock-guarded Linux evdev button/axis normalizer and modifier-aware chord matcher.
  *
  * Guarantees:
  * - Holding a modifier (e.g. `GUIDE`) and pressing a chord (`GUIDE + A` or repeated `GUIDE + DPAD_RIGHT`)
  *   suppresses any single-key `GUIDE` short-press release misfire and cancels any armed `GUIDE` long-hold timer.
  * - Leaf short-press chords (`holdMs == 0` with no long-hold sibling and no larger superset binding) fire
  *   immediately on button-down so repeated taps while holding a modifier are instantaneous.
  * - Ambiguous short-press bindings (which also have a long-hold binding on the same buttons, or are a strict
  *   subset of another active chord) fire cleanly on button-up only if no extra button was pressed and no
  *   long-hold fired during that hold.
  */
private[gamepad] object EvdevCodes:
  val EvSyn = 0x00
  val EvKey = 0x01
  val EvAbs = 0x03

  val AbsZ = 0x02 // LT analog (0..255 or 0..1023)
  val AbsRz = 0x05 // RT analog (0..255 or 0..1023)
  val AbsHat0X = 0x10 // D-pad X (-1, 0, +1)
  val AbsHat0Y = 0x11 // D-pad Y (-1, 0, +1)

  val TriggerPressThreshold = 64
  val TriggerReleaseThreshold = 32

  def keyToButton(code: Int): Option[GamepadButton] = code match
    case 0x130 => Some(GamepadButton.A)
    case 0x131 => Some(GamepadButton.B)
    case 0x133 => Some(GamepadButton.X)
    case 0x134 => Some(GamepadButton.Y)
    case 0x136 => Some(GamepadButton.LB)
    case 0x137 => Some(GamepadButton.RB)
    case 0x138 => Some(GamepadButton.LT)
    case 0x139 => Some(GamepadButton.RT)
    case 0x13a => Some(GamepadButton.SELECT)
    case 0x13b => Some(GamepadButton.START)
    case 0x13c => Some(GamepadButton.GUIDE)
    case 0x13d => Some(GamepadButton.L3)
    case 0x13e => Some(GamepadButton.R3)
    case 0x220 => Some(GamepadButton.DPAD_UP)
    case 0x221 => Some(GamepadButton.DPAD_DOWN)
    case 0x222 => Some(GamepadButton.DPAD_LEFT)
    case 0x223 => Some(GamepadButton.DPAD_RIGHT)
    case _     => None

private[gamepad] final case class ChordSpec(
    name: String,
    buttons: Set[GamepadButton],
    orderedButtons: Vector[GamepadButton],
    holdMs: Int,
    cooldownMs: Int
)

private[gamepad] final case class FiredChord(
    name: String,
    buttons: Vector[GamepadButton],
    holdMs: Int
)

private[gamepad] trait HoldTimerScheduler:
  def schedule(delayMs: Long)(task: => Unit): () => Unit

private[gamepad] final class GamepadChordEngine(
    timer: HoldTimerScheduler,
    onFire: (FiredChord, String, String) => Unit
):
  import EvdevCodes.*

  private val lock = new Object()
  private var specs = Vector.empty[ChordSpec]
  private var pressed = Set.empty[GamepadButton]
  private var lastFiredAtMs = Map.empty[String, Long]

  private final case class PendingShort(spec: ChordSpec, deviceName: String, devicePath: String)
  private final case class ArmedHold(
      token: Long,
      spec: ChordSpec,
      deviceName: String,
      devicePath: String,
      cancel: () => Unit
  )

  private var nextHoldToken: Long = 1L
  private var pendingShort: Option[PendingShort] = None
  private var armedHold: Option[ArmedHold] = None
  // Tracks whether extra buttons or a hold/chord already fired before returning to empty or subset state
  private var chordConsumedSinceMatched: Boolean = false

  def setBindings(activeSpecs: Vector[ChordSpec]): Unit = lock.synchronized {
    specs = activeSpecs
    cancelArmedHoldLocked()
    pendingShort = None
  }

  def pressedSnapshot: Vector[String] = lock.synchronized {
    pressed.toVector.sortBy(_.ordinal).map(_.toString)
  }

  def resetInputs(): Unit = lock.synchronized {
    cancelArmedHoldLocked()
    pendingShort = None
    pressed = Set.empty
    chordConsumedSinceMatched = false
  }

  /** Feed raw 24-byte 64-bit Linux `struct input_event` frames (`bytesRead` multiple of 24). */
  def feedEvdevBytes(
      raw: Array[Byte],
      bytesRead: Int,
      nowMs: Long,
      deviceName: String,
      devicePath: String
  ): Unit =
    val buf = ByteBuffer.wrap(raw, 0, bytesRead).order(ByteOrder.LITTLE_ENDIAN)
    var off = 0
    while off + 24 <= bytesRead do
      val evType = buf.getShort(off + 16) & 0xffff
      val evCode = buf.getShort(off + 18) & 0xffff
      val evVal = buf.getInt(off + 20)
      if evType != EvSyn then
        processInputEvent(evType, evCode, evVal, nowMs, deviceName, devicePath)
      off += 24

  def processInputEvent(
      evType: Int,
      evCode: Int,
      evVal: Int,
      nowMs: Long,
      deviceName: String,
      devicePath: String
  ): Unit =
    if evType == EvKey then
      // Ignore kernel autorepeat value == 2; only react to 1 (down) and 0 (up)
      if evVal == 1 || evVal == 0 then
        keyToButton(evCode).foreach { btn =>
          updateButton(btn, isDown = evVal == 1, nowMs, deviceName, devicePath)
        }
    else if evType == EvAbs then
      evCode match
        case AbsHat0X =>
          if evVal < 0 then
            updateButton(GamepadButton.DPAD_RIGHT, isDown = false, nowMs, deviceName, devicePath)
            updateButton(GamepadButton.DPAD_LEFT, isDown = true, nowMs, deviceName, devicePath)
          else if evVal > 0 then
            updateButton(GamepadButton.DPAD_LEFT, isDown = false, nowMs, deviceName, devicePath)
            updateButton(GamepadButton.DPAD_RIGHT, isDown = true, nowMs, deviceName, devicePath)
          else
            updateButton(GamepadButton.DPAD_LEFT, isDown = false, nowMs, deviceName, devicePath)
            updateButton(GamepadButton.DPAD_RIGHT, isDown = false, nowMs, deviceName, devicePath)
        case AbsHat0Y =>
          if evVal < 0 then
            updateButton(GamepadButton.DPAD_DOWN, isDown = false, nowMs, deviceName, devicePath)
            updateButton(GamepadButton.DPAD_UP, isDown = true, nowMs, deviceName, devicePath)
          else if evVal > 0 then
            updateButton(GamepadButton.DPAD_UP, isDown = false, nowMs, deviceName, devicePath)
            updateButton(GamepadButton.DPAD_DOWN, isDown = true, nowMs, deviceName, devicePath)
          else
            updateButton(GamepadButton.DPAD_UP, isDown = false, nowMs, deviceName, devicePath)
            updateButton(GamepadButton.DPAD_DOWN, isDown = false, nowMs, deviceName, devicePath)
        case AbsZ =>
          if evVal >= TriggerPressThreshold then
            updateButton(GamepadButton.LT, isDown = true, nowMs, deviceName, devicePath)
          else if evVal <= TriggerReleaseThreshold then
            updateButton(GamepadButton.LT, isDown = false, nowMs, deviceName, devicePath)
        case AbsRz =>
          if evVal >= TriggerPressThreshold then
            updateButton(GamepadButton.RT, isDown = true, nowMs, deviceName, devicePath)
          else if evVal <= TriggerReleaseThreshold then
            updateButton(GamepadButton.RT, isDown = false, nowMs, deviceName, devicePath)
        case _ => ()

  def updateButton(
      btn: GamepadButton,
      isDown: Boolean,
      nowMs: Long,
      deviceName: String,
      devicePath: String
  ): Unit =
    var toFire: Option[(FiredChord, String, String)] = None

    lock.synchronized {
      val wasDown = pressed.contains(btn)
      if isDown == wasDown then return

      if isDown then
        // Pressing ANY new button immediately invalidates any smaller subset's pending short-release & hold timer!
        cancelArmedHoldLocked()
        pendingShort = None
        pressed = pressed + btn
        chordConsumedSinceMatched = false

        val exactShort = specs.find(s => s.holdMs == 0 && s.buttons == pressed)
        val exactHold = specs.find(s => s.holdMs > 0 && s.buttons == pressed)
        val hasLargerSuperset = specs.exists(s => s.buttons.size > pressed.size && pressed.subsetOf(s.buttons))

        // Arm long-hold timer if an exact hold binding exists on the currently pressed chord
        exactHold.foreach { holdSpec =>
          nextHoldToken += 1L
          val tok = nextHoldToken
          val cancelFn = timer.schedule(holdSpec.holdMs.toLong) {
            onHoldTimerExpired(tok, System.currentTimeMillis())
          }
          armedHold = Some(ArmedHold(tok, holdSpec, deviceName, devicePath, cancelFn))
        }

        exactShort.foreach { shortSpec =>
          if exactHold.isEmpty && !hasLargerSuperset then
            // Leaf short-press chord: fire immediately on keydown!
            chordConsumedSinceMatched = true
            if canFireLocked(shortSpec, nowMs) then
              lastFiredAtMs = lastFiredAtMs.updated(shortSpec.name, nowMs)
              toFire = Some((FiredChord(shortSpec.name, shortSpec.orderedButtons, 0), deviceName, devicePath))
          else
            // Defer until clean release so long-hold or larger modifier chords can supersede without misfiring
            pendingShort = Some(PendingShort(shortSpec, deviceName, devicePath))
        }
      else
        // Button released
        cancelArmedHoldLocked()
        val pendingOpt = pendingShort
        pendingShort = None

        pendingOpt.foreach { ps =>
          if !chordConsumedSinceMatched && ps.spec.buttons.contains(btn) then
            chordConsumedSinceMatched = true
            if canFireLocked(ps.spec, nowMs) then
              lastFiredAtMs = lastFiredAtMs.updated(ps.spec.name, nowMs)
              toFire = Some((FiredChord(ps.spec.name, ps.spec.orderedButtons, 0), ps.deviceName, ps.devicePath))
        }

        pressed = pressed - btn
        if pressed.isEmpty then
          chordConsumedSinceMatched = false
    }

    toFire.foreach { (fc, devName, devPath) =>
      onFire(fc, devName, devPath)
    }

  private[gamepad] def onHoldTimerExpired(token: Long, nowMs: Long): Unit =
    var toFire: Option[(FiredChord, String, String)] = None
    lock.synchronized {
      armedHold match
        case Some(armed) if armed.token == token && pressed == armed.spec.buttons =>
          armedHold = None
          pendingShort = None
          chordConsumedSinceMatched = true
          if canFireLocked(armed.spec, nowMs) then
            lastFiredAtMs = lastFiredAtMs.updated(armed.spec.name, nowMs)
            toFire = Some(
              (
                FiredChord(armed.spec.name, armed.spec.orderedButtons, armed.spec.holdMs),
                armed.deviceName,
                armed.devicePath
              )
            )
        case _ => ()
    }
    toFire.foreach { (fc, devName, devPath) =>
      onFire(fc, devName, devPath)
    }

  private def canFireLocked(spec: ChordSpec, nowMs: Long): Boolean =
    lastFiredAtMs.get(spec.name).forall(prev => nowMs - prev >= spec.cooldownMs.toLong)

  private def cancelArmedHoldLocked(): Unit =
    armedHold.foreach(_.cancel())
    armedHold = None
