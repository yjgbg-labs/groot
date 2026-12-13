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

case class KvWrite(key: String, value: String) derives JsonModel
private[groot] case class InvalidKv(message: String) extends RuntimeException(message)
private[groot] case class KvLimit(message: String) extends RuntimeException(message)
private[groot] case class KvStorageError(message: String) extends RuntimeException(message)
