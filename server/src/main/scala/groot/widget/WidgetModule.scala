package groot.widget

import cats.effect.{IO, Resource}
import framework.http.ErrorBody
import framework.rpc.CommandsScope
import framework.rpcDsl.*
import groot.{Configured, GrootHome, GrootModule}
import groot.core.config.ConfigRegistry
import groot.core.kv.KvService

object WidgetModule extends GrootModule[(GrootHome, KvService), WidgetService], Configured["widget", WidgetConfig]:
  override def service(in: (GrootHome, KvService)): ConfigRegistry ?=> Resource[IO, WidgetService] =
    val (home, kv) = in
    WidgetService.resource(home.path, config = currentConfig, kv = Some(kv))

  override def routes(service: WidgetService): CommandsScope ?=> Unit = commands("widget") {
    description("Manage persistent status items and subscribe to complete live snapshots")
    val invalid = response.json[ErrorBody](400) { description("Invalid widget item") }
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
    command[SSE[WidgetSnapshot]]("subscribe") {
      exposeOn(cli)
      description("Stream the latest complete snapshot immediately, on changes, and every 15 seconds; reconnect to resynchronize")
      handle { cats.effect.IO.pure(SSE(service.subscribe)) }
    }
  }
