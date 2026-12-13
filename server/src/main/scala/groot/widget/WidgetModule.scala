package groot.widget

import cats.effect.{IO, Resource}
import framework.http.ErrorBody
import framework.rpc.CommandsScope
import framework.rpcDsl.*
import fs2.concurrent.Signal
import groot.{GrootModule, ServerContext}

object WidgetModule extends GrootModule[WidgetService, WidgetConfig]("widget", WidgetConfig()):
  override def service(ctx: ServerContext, cfg: Signal[IO, WidgetConfig]): Resource[IO, WidgetService] =
    WidgetService.resource(ctx.home, config = cfg.get, kv = Some(ctx.kv))

  override def routes(service: WidgetService): CommandsScope ?=> Unit = commands("widget") {
    description("Manage persistent widget items and window settings; subscribe to complete live snapshots")
    val invalid = response.json[ErrorBody](400) { description("Invalid widget item or settings") }
    val large = response.json[ErrorBody](413) { description("Widget exceeds its item or snapshot limit") }
    recover {
      case error: InvalidWidget => invalid(ErrorBody("invalid_widget", error.getMessage))
      case error: WidgetLimit => large(ErrorBody("widget_limit", error.getMessage))
    }
    command[Vector[WidgetItem]]("show") {
      description("Read all items sorted by order and key")
      handle { service.show }
    }
    command[WidgetItem]("set") {
      description("Create or replace an item; omitted/empty value shows three signal lamps")
      val key = param[String]("key", "Item key (1..128 ASCII letters, digits, dots, underscores or hyphens)") {
        pattern(s"^${WidgetService.KeyPattern}$$")
      }
      val label = param[String]("label", "Single-line item label (1..24 characters after trim)") { minLength(1) }
      val itemValue = param[Option[String]]("value", "Optional single-line status text; label + value <= 40 characters")
      val color = param[WidgetColor]("color", "Signal lamp color: red, yellow or green") { default(WidgetColor.green) }
      val order = param[Int]("order", "Display sort order (ascending, then by key)") { default(0) }
      handle { service.set(WidgetUpdate(key.value, label.value, itemValue.value, color.value, order.value)) }
    }
    command[Boolean]("delete") {
      description("Delete an item; return whether it existed")
      val key = param[String]("key", "Item key") { pattern(s"^${WidgetService.KeyPattern}$$") }
      handle { service.delete(key.value) }
    }
    commands("config") {
      command[WidgetSettings]("read") {
        description("Read shared window settings; positions are logical points from the main screen's top-left")
        handle { service.config }
      }
      command[WidgetSettings]("write") {
        description("Replace the complete window settings; omitted fields take their defaults")
        val x = param[Option[Int]]("x", "Window X position (-65536..65536; supply together with y)")
        val y = param[Option[Int]]("y", "Window Y position (-65536..65536; supply together with x)")
        val width = param[Int]("width", "Window width in logical points (240..1600)") { default(440); minimum(240); maximum(1600) }
        val topMost = param[Boolean]("topMost", "Keep widget window above normal windows") { default(true) }
        val opacity = param[Double]("opacity", "Window opacity (0.2..1.0)") { default(0.96); minimum(0.2); maximum(1.0) }
        val fontSize = param[Int]("fontSize", "Font size in logical points (8..32)") { default(14); minimum(8); maximum(32) }
        val rowHeight = param[Int]("rowHeight", "Row height in logical points (max(24, fontSize+8)..120)") { default(40); minimum(24); maximum(120) }
        handle {
          service.writeConfig(
            WidgetSettings(x.value, y.value, width.value, topMost.value, opacity.value, fontSize.value, rowHeight.value)
          )
        }
      }
    }
    command[SSE[WidgetSnapshot]]("subscribe") {
      exposeOn(cli)
      description("Stream the latest complete snapshot immediately, on changes, and every 15 seconds; reconnect to resynchronize")
      handle { cats.effect.IO.pure(SSE(service.subscribe)) }
    }
  }
