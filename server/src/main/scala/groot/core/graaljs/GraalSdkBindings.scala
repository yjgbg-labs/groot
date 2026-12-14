package groot.core.graaljs

import java.util.HashMap as JavaHashMap
import java.util.Map as JavaMap
import org.graalvm.polyglot.{Context, PolyglotException, Value}
import org.graalvm.polyglot.proxy.{ProxyArray, ProxyExecutable, ProxyObject}
import scala.util.control.NonFatal

/** Builds the SDK in Scala lazily from a precomputed `CommandNode` tree; guest built-ins supply native Promises, JSON values and Errors. */
private[graaljs] final class GraalSdkBindings(
    context: Context,
    root: GraalCommandSdk.CommandNode,
    submit: (String, String, Value, Value) => Unit
):
  private val global = context.getBindings("js").getMember("globalThis")
  private val promise = global.getMember("Promise")
  private val error = global.getMember("Error")
  private val json = global.getMember("JSON")
  private val stringify = json.getMember("stringify")
  private val parse = json.getMember("parse")

  private def materialize(node: GraalCommandSdk.CommandNode): ProxyObject =
    node.id match
      case Some(id) => new Command(id, node)
      case None     => new Namespace(node)

  private class Namespace(node: GraalCommandSdk.CommandNode) extends ProxyObject:
    private var cache: JavaHashMap[String, ProxyObject] = null

    def getMember(name: String): AnyRef =
      node.children.get(name) match
        case None => null
        case Some(childNode) =>
          if cache == null then cache = new JavaHashMap[String, ProxyObject](4)
          val existing = cache.get(name)
          if existing != null then existing
          else
            val created = materialize(childNode)
            cache.put(name, created)
            created

    def hasMember(name: String): Boolean = node.children.contains(name)
    def getMemberKeys(): AnyRef = ProxyArray.fromArray(node.memberKeys*)
    def putMember(name: String, value: Value): Unit = throw new UnsupportedOperationException("Command tree is read-only")
    override def removeMember(name: String): Boolean = throw new UnsupportedOperationException("Command tree is read-only")

  private class Command(id: String, node: GraalCommandSdk.CommandNode) extends Namespace(node) with ProxyExecutable:
    def execute(arguments: Value*): AnyRef = promise.newInstance(GraalSdkSession.callback { callbacks =>
      val resolve = callbacks(0)
      val reject = callbacks(1)
      try
        val input = arguments.headOption.fold("") { argument =>
          val encoded = stringify.execute(argument)
          // JSON.stringify(undefined) yields undefined, while JSON.stringify(null) yields the string "null".
          if encoded.isNull && argument.isNull then ""
          else
            require(encoded.isString, "Command input must be JSON serializable")
            encoded.asString()
        }
        // ISOLATED host access scopes callback arguments; keep them until the queued reply is delivered.
        resolve.pin()
        reject.pin()
        submit(id, input, resolve, reject)
      catch
        case cause: PolyglotException if cause.isGuestException && !cause.isResourceExhausted =>
          reject.execute(cause.getGuestObject)
        case cause: PolyglotException => throw cause
        case NonFatal(cause) => reject.execute(error.newInstance(message(cause)))
      null
    })

  def install(): Unit =
    val descriptor = ProxyObject.fromMap(JavaMap.of[String, Object](
      "value", materialize(root),
      "enumerable", java.lang.Boolean.TRUE,
      "writable", java.lang.Boolean.FALSE,
      "configurable", java.lang.Boolean.FALSE))
    global.getMember("Object").getMember("defineProperty").execute(global, "tools", descriptor)
    ()

  /** Called on the Context's execution thread, never from an IO completion callback. */
  def deliver(id: String, resolve: Value, reject: Value, result: Either[Throwable, String]): Unit =
    result match
      case Left(cause) => reject.execute(error.newInstance(message(cause)))
      case Right(text) =>
        val response = parse.execute(text)
        val status = response.getMember("status").asInt()
        if status >= 200 && status < 300 then resolve.execute(response)
        else
          val body = stringify.execute(response.getMember("body")).asString()
          val failure = error.newInstance(s"$id: HTTP $status\n$body")
          failure.putMember("name", "ApiError")
          failure.putMember("operationId", id)
          failure.putMember("response", response)
          reject.execute(failure)

  private def message(cause: Throwable): String =
    Option(cause.getMessage).getOrElse(cause.getClass.getSimpleName).take(8192)
