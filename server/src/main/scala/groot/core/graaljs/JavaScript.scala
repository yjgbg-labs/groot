package groot.core.graaljs

import java.net.URI
import org.graalvm.polyglot.Source

/** Text adapters use an async entry point to support top-level await. Returns a native Graal Source. */
private[groot] object JavaScript:
  val maxSourceBytes: Int = Limits.maxSourceBytes
  private[graaljs] val prefix = "(async () => {"
  private[graaljs] val suffix = "\n})()"
  private[graaljs] val maxExecutableBytes: Int = maxSourceBytes + 1024

  def source(text: String, name: String = "inline.graal.js", cached: Boolean = false): Source =
    Validation.source(text)
    Source.newBuilder("js", s"$prefix$text$suffix", name)
      .uri(URI.create(s"graaljs:/$name")).cached(cached).buildLiteral()

  def functionSource(text: String, params: List[String], name: String, cached: Boolean = true): Source =
    Validation.source(text)
    val head = s"(async (${params.mkString(", ")}) => {"
    val tail = "\n})"
    Source.newBuilder("js", s"$head$text$tail", name)
      .uri(URI.create(s"graaljs:/$name")).cached(cached).buildLiteral()
