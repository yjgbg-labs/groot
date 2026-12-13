package groot.core.kv

import framework.model.JsonModel
import framework.validation.{Validator, contract}
import groot.core.config.ConfigSection

final case class KvConfig(
    @contract[String](s => !s.contains('\u0000') && (s.isEmpty || s.trim.nonEmpty), "must not be blank or contain NUL")
    file: String = ""
) derives JsonModel, Validator

object KvConfig:
  val Section: ConfigSection[KvConfig] = ConfigSection("kv", KvConfig())

case class KvWrite(
    @contract[String](
      k => k != null && k.nonEmpty && !k.contains('\u0000') && k.codePointCount(0, k.length) <= 256,
      "Key must contain 1 to 256 characters without NUL bytes"
    )
    key: String,
    value: String
) derives JsonModel, Validator
private[groot] case class InvalidKv(message: String) extends RuntimeException(message)
private[groot] case class KvLimit(message: String) extends RuntimeException(message)
private[groot] case class KvStorageError(message: String) extends RuntimeException(message)
