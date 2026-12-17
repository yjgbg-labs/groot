package groot.stream

import io.circe.{Json, JsonObject}
import java.util.regex.Pattern
import scala.util.Try

/** Lightweight JSON Schema validator (Draft-07 / 2020-12 core subset) with zero external dependencies. */
object JsonSchemaValidator:
  private val validTypes = Set("object", "array", "string", "number", "integer", "boolean", "null")

  def validateSchema(schema: Json, path: String = "$"): Either[String, Unit] =
    if schema.isBoolean then Right(())
    else
      schema.asObject match
        case None => Left(s"$path: schema must be a JSON object or boolean")
        case Some(obj) => validateSchemaObject(obj, path)

  private def validateSchemaObject(obj: JsonObject, path: String): Either[String, Unit] =
    val checks: List[Either[String, Unit]] = List(
      obj("type").map { t =>
        t.asString match
          case Some(s) if validTypes.contains(s) => Right(())
          case Some(s) => Left(s"$path.type: unsupported type '$s'")
          case None =>
            t.asArray match
              case Some(arr) if arr.nonEmpty && arr.forall(_.asString.exists(validTypes.contains)) => Right(())
              case _ => Left(s"$path.type: must be a valid type name or non-empty array of type names")
      }.getOrElse(Right(())),
      obj("required").map { r =>
        r.asArray match
          case Some(arr) if arr.forall(_.isString) => Right(())
          case _ => Left(s"$path.required: must be an array of strings")
      }.getOrElse(Right(())),
      obj("properties").map { p =>
        p.asObject match
          case Some(props) =>
            props.toList.foldLeft[Either[String, Unit]](Right(())) {
              case (acc, (k, v)) => acc.flatMap(_ => validateSchema(v, s"$path.properties.$k"))
            }
          case None => Left(s"$path.properties: must be an object")
      }.getOrElse(Right(())),
      obj("additionalProperties").map { ap =>
        validateSchema(ap, s"$path.additionalProperties")
      }.getOrElse(Right(())),
      obj("items").map { items =>
        validateSchema(items, s"$path.items")
      }.getOrElse(Right(())),
      obj("enum").map { e =>
        e.asArray match
          case Some(arr) if arr.nonEmpty => Right(())
          case _ => Left(s"$path.enum: must be a non-empty array")
      }.getOrElse(Right(())),
      obj("pattern").map { p =>
        p.asString match
          case Some(regex) => Try(Pattern.compile(regex)).toEither.left.map(err => s"$path.pattern: invalid regex: ${err.getMessage}").map(_ => ())
          case None => Left(s"$path.pattern: must be a string")
      }.getOrElse(Right(())),
      checkIntKeyword(obj, "minLength", path, nonNegative = true),
      checkIntKeyword(obj, "maxLength", path, nonNegative = true),
      checkIntKeyword(obj, "minItems", path, nonNegative = true),
      checkIntKeyword(obj, "maxItems", path, nonNegative = true),
      checkNumKeyword(obj, "minimum", path),
      checkNumKeyword(obj, "maximum", path),
      checkNumKeyword(obj, "exclusiveMinimum", path),
      checkNumKeyword(obj, "exclusiveMaximum", path),
      checkSchemaList(obj, "allOf", path),
      checkSchemaList(obj, "anyOf", path),
      checkSchemaList(obj, "oneOf", path),
      obj("not").map(n => validateSchema(n, s"$path.not")).getOrElse(Right(()))
    )
    checks.collectFirst { case Left(err) => Left(err) }.getOrElse(Right(()))

  private def checkIntKeyword(obj: JsonObject, key: String, path: String, nonNegative: Boolean): Either[String, Unit] =
    obj(key) match
      case None => Right(())
      case Some(v) =>
        v.asNumber.flatMap(_.toInt) match
          case Some(n) if !nonNegative || n >= 0 => Right(())
          case _ => Left(s"$path.$key: must be a ${if nonNegative then "non-negative " else ""}integer")

  private def checkNumKeyword(obj: JsonObject, key: String, path: String): Either[String, Unit] =
    obj(key) match
      case None => Right(())
      case Some(v) if v.isNumber => Right(())
      case Some(_) => Left(s"$path.$key: must be a number")

  private def checkSchemaList(obj: JsonObject, key: String, path: String): Either[String, Unit] =
    obj(key) match
      case None => Right(())
      case Some(v) =>
        v.asArray match
          case Some(arr) if arr.nonEmpty =>
            arr.zipWithIndex.foldLeft[Either[String, Unit]](Right(())) {
              case (acc, (s, idx)) => acc.flatMap(_ => validateSchema(s, s"$path.$key[$idx]"))
            }
          case _ => Left(s"$path.$key: must be a non-empty array of schemas")

  def validate(schema: Json, value: Json, path: String = "$"): List[String] =
    schema.asBoolean match
      case Some(true)  => Nil
      case Some(false) => List(s"$path: value is disallowed by false schema")
      case None =>
        schema.asObject match
          case None      => List(s"$path: invalid schema")
          case Some(obj) => validateAgainstObject(obj, value, path)

  private def validateAgainstObject(schema: JsonObject, value: Json, path: String): List[String] =
    val errors = List.newBuilder[String]

    // type
    schema("type").foreach { typeSpec =>
      val allowed: Set[String] = typeSpec.asString.map(Set(_)).getOrElse(
        typeSpec.asArray.map(_.flatMap(_.asString).toSet).getOrElse(Set.empty)
      )
      if allowed.nonEmpty && !matchesAnyType(value, allowed) then
        errors += s"$path: expected ${allowed.toList.sorted.mkString(" | ")}, got ${typeName(value)}"
    }

    // const
    schema("const").foreach { expected =>
      if value != expected then
        errors += s"$path: expected constant ${expected.noSpaces}"
    }

    // enum
    schema("enum").flatMap(_.asArray).foreach { allowed =>
      if !allowed.contains(value) then
        errors += s"$path: value must be one of ${allowed.map(_.noSpaces).mkString(", ")}"
    }

    // string keywords
    value.asString.foreach { str =>
      val len = str.codePointCount(0, str.length)
      schema("minLength").flatMap(_.asNumber).flatMap(_.toInt).foreach { min =>
        if len < min then errors += s"$path: string length $len is less than minLength $min"
      }
      schema("maxLength").flatMap(_.asNumber).flatMap(_.toInt).foreach { max =>
        if len > max then errors += s"$path: string length $len exceeds maxLength $max"
      }
      schema("pattern").flatMap(_.asString).foreach { regex =>
        if !Pattern.compile(regex).matcher(str).find() then
          errors += s"$path: string does not match pattern '$regex'"
      }
    }

    // numeric keywords
    value.asNumber.foreach { num =>
      val bd = num.toBigDecimal.getOrElse(BigDecimal(num.toDouble))
      schema("minimum").flatMap(_.asNumber).flatMap(_.toBigDecimal).foreach { min =>
        if bd < min then errors += s"$path: $bd is less than minimum $min"
      }
      schema("maximum").flatMap(_.asNumber).flatMap(_.toBigDecimal).foreach { max =>
        if bd > max then errors += s"$path: $bd exceeds maximum $max"
      }
      schema("exclusiveMinimum").flatMap(_.asNumber).flatMap(_.toBigDecimal).foreach { min =>
        if bd <= min then errors += s"$path: $bd must be greater than $min"
      }
      schema("exclusiveMaximum").flatMap(_.asNumber).flatMap(_.toBigDecimal).foreach { max =>
        if bd >= max then errors += s"$path: $bd must be less than $max"
      }
    }

    // object keywords
    value.asObject.foreach { obj =>
      schema("required").flatMap(_.asArray).foreach { req =>
        req.flatMap(_.asString).foreach { field =>
          if !obj.contains(field) then
            errors += s"$path.$field: missing required property"
        }
      }
      val props = schema("properties").flatMap(_.asObject).getOrElse(JsonObject.empty)
      props.toList.foreach { (field, propSchema) =>
        obj(field).foreach { fieldVal =>
          errors ++= validate(propSchema, fieldVal, s"$path.$field")
        }
      }
      schema("additionalProperties").foreach { apSchema =>
        obj.toList.foreach { (field, fieldVal) =>
          if !props.contains(field) then
            apSchema.asBoolean match
              case Some(false) => errors += s"$path.$field: additional property is not allowed"
              case Some(true)  => ()
              case None        => errors ++= validate(apSchema, fieldVal, s"$path.$field")
        }
      }
    }

    // array keywords
    value.asArray.foreach { arr =>
      schema("minItems").flatMap(_.asNumber).flatMap(_.toInt).foreach { min =>
        if arr.size < min then errors += s"$path: array size ${arr.size} is less than minItems $min"
      }
      schema("maxItems").flatMap(_.asNumber).flatMap(_.toInt).foreach { max =>
        if arr.size > max then errors += s"$path: array size ${arr.size} exceeds maxItems $max"
      }
      schema("items").foreach { itemSchema =>
        arr.zipWithIndex.foreach { (elem, idx) =>
          errors ++= validate(itemSchema, elem, s"$path[$idx]")
        }
      }
    }

    // combinators
    schema("allOf").flatMap(_.asArray).foreach { subSchemas =>
      subSchemas.foreach { sub => errors ++= validate(sub, value, path) }
    }
    schema("anyOf").flatMap(_.asArray).foreach { subSchemas =>
      if !subSchemas.exists(sub => validate(sub, value, path).isEmpty) then
        errors += s"$path: value does not match any schema in anyOf"
    }
    schema("oneOf").flatMap(_.asArray).foreach { subSchemas =>
      val matched = subSchemas.count(sub => validate(sub, value, path).isEmpty)
      if matched != 1 then
        errors += s"$path: value must match exactly one schema in oneOf (matched $matched)"
    }
    schema("not").foreach { notSchema =>
      if validate(notSchema, value, path).isEmpty then
        errors += s"$path: value must not match schema in not"
    }

    errors.result()

  private def matchesAnyType(value: Json, allowed: Set[String]): Boolean =
    allowed.exists {
      case "object"  => value.isObject
      case "array"   => value.isArray
      case "string"  => value.isString
      case "boolean" => value.isBoolean
      case "null"    => value.isNull
      case "number"  => value.isNumber
      case "integer" => value.asNumber.exists(n => n.toBigDecimal.exists(_.isWhole))
      case _         => false
    }

  private def typeName(value: Json): String =
    if value.isObject then "object"
    else if value.isArray then "array"
    else if value.isString then "string"
    else if value.isBoolean then "boolean"
    else if value.isNull then "null"
    else if value.asNumber.exists(_.toBigDecimal.exists(_.isWhole)) then "integer"
    else "number"
