package framework.runtime

import cats.effect.{IO, Ref, Resource}
import cats.effect.kernel.Outcome
import cats.syntax.all.*
import framework.http.EndpointSpec
import io.circe.Json
import java.nio.charset.StandardCharsets.UTF_8
import java.time.Instant
import org.http4s.{Request, Response}

/** One compact JSON line per matched command (emitted on stream close for streaming responses). */
private[runtime] object AccessLog:
  private val maxValueBytes = 2048
  private val maxLineBytes = 8192

  private case class State(
      inputs: Vector[(String, Json)] = Vector.empty,
      streaming: Boolean = false,
      error: Option[String] = None
  )

  final class Context private[AccessLog] (state: Option[Ref[IO, State]]):
    def input(name: String, value: => Option[Json]): IO[Unit] =
      state.fold(IO.unit)(ref => IO.defer {
        value.fold(IO.unit)(json => ref.update(s => s.copy(inputs = s.inputs :+ (name -> bounded(json)))))
      })

    def streaming: IO[Unit] = state.fold(IO.unit)(_.update(_.copy(streaming = true)))
    def failed(error: Throwable): IO[Unit] =
      state.fold(IO.unit)(_.update(_.copy(error = Some(error.getClass.getName))))

  private val disabled = new Context(None)

  // A prefix always ends at a complete Unicode code point.
  private def shorten(text: String, count: Int): String =
    if text.length <= count then text
    else text.take(if Character.isHighSurrogate(text.charAt(count - 1)) then count - 1 else count) + "…"

  private def bounded(value: Json): Json =
    val encoded = value.noSpaces
    if encoded.getBytes(UTF_8).length <= maxValueBytes then value
    else Json.obj("truncated" -> Json.True, "preview" -> Json.fromString(shorten(encoded, 256)))

  private def write(fields: Vector[(String, Json)], inputs: Vector[(String, Json)]): IO[Unit] = IO.blocking {
    var kept = inputs
    def line: String =
      val extra =
        (if kept.nonEmpty then Vector("params" -> Json.fromFields(kept)) else Vector.empty) ++
          (if kept.size != inputs.size then Vector("paramsTruncated" -> Json.True) else Vector.empty)
      Json.fromFields(fields ++ extra).noSpaces
    var rendered = line
    while rendered.getBytes(UTF_8).length > maxLineBytes && kept.nonEmpty do
      kept = kept.dropRight(1)
      rendered = line
    // PrintStream.println keeps concurrent access records on separate lines.
    System.out.println(rendered)
  }.handleError(_ => ())

  def apply(
      enabled: Boolean,
      request: Request[IO],
      endpoint: Option[EndpointSpec]
  )(run: Context => IO[Response[IO]]): IO[Response[IO]] =
    endpoint match
      case Some(spec) if enabled && !spec.logSkip =>
        for
          started <- IO.monotonic
          state <- Ref.of[IO, State](State())
          closed <- Ref.of[IO, Boolean](false)
          context = new Context(Some(state))
          response <- {
            def emit(status: Option[Int], error: Option[String] = None): IO[Unit] =
              (IO.realTime, IO.monotonic, state.get).tupled.flatMap { (now, end, snapshot) =>
                val fields = Vector(
                  "type" -> Json.fromString("access"),
                  "time" -> Json.fromString(Instant.ofEpochMilli(now.toMillis).toString),
                  "command" -> Json.fromString(shorten(spec.operationId, 256)),
                  "status" -> status.fold(Json.Null)(Json.fromInt),
                  "durationMs" -> Json.fromLong((end - started).toMillis)
                ) ++ error.orElse(snapshot.error).map(e => "error" -> Json.fromString(shorten(e, 256)))
                write(fields, snapshot.inputs)
              }

            IO.uncancelable { poll =>
              poll(IO.defer(run(context))).guaranteeCase {
                case Outcome.Canceled() => emit(None)
                case Outcome.Errored(error) => emit(None, Some(error.getClass.getName))
                case _ => IO.unit
              }.flatMap { response =>
                state.get.flatMap { snapshot =>
                  if snapshot.streaming && request.method.name != "HEAD" then
                    IO.pure(
                      response.withBodyStream(response.body.onFinalizeCase { exit =>
                        closed.getAndSet(true).flatMap {
                          case true => IO.unit
                          case false =>
                            val streamErr = exit match
                              case Resource.ExitCase.Errored(error) => Some(error.getClass.getName)
                              case _ => None
                            emit(Some(response.status.code), streamErr)
                        }
                      })
                    )
                  else emit(Some(response.status.code)).as(response)
                }
              }
            }
          }
        yield response
      case _ => run(disabled)
