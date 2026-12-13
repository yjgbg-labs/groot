package groot.widget

import framework.model.JsonModel
import framework.validation.*

final case class WidgetConfig(
    @positive maxItems: Int = WidgetService.maxItems,
    @duration heartbeat: String = "15s"
) derives JsonModel, Validator

enum WidgetColor derives JsonModel:
  case red, yellow, green

@contract[WidgetUpdate](
  u => {
    val label = u.label.trim
    val value = u.value.map(_.trim).filter(_.nonEmpty)
    val count = (s: String) => s.codePointCount(0, s.length)
    label.nonEmpty && count(label) <= 24 &&
      count(label) + value.fold(0)(count) <= 40 &&
      !(label + value.getOrElse("")).exists(Character.isISOControl)
  },
  "label must be 1..24 single-line characters, and label + value must total at most 40 single-line characters"
)
case class WidgetUpdate(
    @pattern("[A-Za-z0-9][A-Za-z0-9._-]{0,127}") key: String,
    label: String,
    value: Option[String] = None,
    color: WidgetColor = WidgetColor.green,
    order: Int = 0
) derives JsonModel, Validator

case class WidgetItem(key: String, label: String, value: Option[String], color: WidgetColor,
    order: Int, updatedAt: String) derives JsonModel

@contract[WidgetSettings](
  s => s.x.isDefined == s.y.isDefined && s.rowHeight >= math.max(24, s.fontSize + 8),
  "x and y must be supplied together, and rowHeight must be at least max(24, fontSize + 8)"
)
case class WidgetSettings(
    @range(-65536, 65536) x: Option[Int] = None,
    @range(-65536, 65536) y: Option[Int] = None,
    @range(240, 1600) width: Int = 440,
    topMost: Boolean = true,
    @minDouble(0.2) @maxDouble(1.0) opacity: Double = 0.96,
    @range(8, 32) fontSize: Int = 14,
    @range(24, 120) rowHeight: Int = 40
) derives JsonModel, Validator

case class WidgetSnapshot(revision: String, serverTime: String, items: Vector[WidgetItem],
    settings: WidgetSettings) derives JsonModel

private[widget] case class WidgetState(
    @nonNegative revision: Long = 0,
    items: Vector[WidgetItem] = Vector.empty,
    settings: WidgetSettings = WidgetSettings()
) derives JsonModel, Validator

case class InvalidWidget(message: String) extends RuntimeException(message)
case class WidgetLimit(message: String) extends RuntimeException(message)
