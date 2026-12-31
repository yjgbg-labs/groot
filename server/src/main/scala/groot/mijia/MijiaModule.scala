package groot.mijia

import cats.effect.{IO, Resource}
import framework.http.ErrorBody
import framework.rpc.{CommandsScope, PlainText, SSE}
import framework.rpcDsl.*
import groot.{Configured, GrootModule}
import groot.core.config.ConfigRegistry
import groot.core.kv.KvService
import java.net.http.HttpClient

object MijiaModule extends GrootModule[(KvService, HttpClient), MijiaService], Configured["mijia", MijiaConfig]:
  override def service(in: (KvService, HttpClient)): ConfigRegistry ?=> Resource[IO, MijiaService] =
    val (kv, http) = in
    MijiaService.resource(kv, config = currentConfig, httpClient = Some(http))

  override def routes(service: MijiaService): CommandsScope ?=> Unit = commands("mijia") {
    description("Control Xiaomi Mijia smart home devices via MIoT Spec, read multi-member body composition scales, and query Mi Fitness wearable health metrics")
    exposeOn(cli, codemode, graaljs)

    val invalid = response.json[ErrorBody](400) { description("Invalid Mijia parameter, unsupported region or rejected MIoT request") }
    val unauth = response.json[ErrorBody](401) { description("Not logged in to Xiaomi Cloud or passToken/session expired") }
    val forbidden = response.json[ErrorBody](403) { description("Xiaomi Cloud permission denied or blocked by local controlPolicy") }
    val missing = response.json[ErrorBody](404) { description("Mijia device, scale member, MIoT spec or endpoint not found") }
    val large = response.json[ErrorBody](413) { description("Xiaomi Cloud response exceeds configured maxJsonBytes") }
    val rateLimited = response.json[ErrorBody](429) { description("Xiaomi Cloud rate limit exceeded") }
    val upstream = response.json[ErrorBody](502) { description("Xiaomi IoT or Mi Health upstream error") }
    val timedOut = response.json[ErrorBody](504) { description("Xiaomi Cloud request, offline device or QR code scan timed out") }

    recover { case e: MijiaFailure =>
      val b = ErrorBody(e.code, e.getMessage)
      e.code match
        case "invalid_mijia"         => invalid(b)
        case "mijia_unauthenticated" => unauth(b)
        case "mijia_forbidden"       => forbidden(b)
        case "mijia_not_found"       => missing(b)
        case "mijia_limit"           => large(b)
        case "mijia_rate_limited"    => rateLimited(b)
        case "mijia_timeout"         => timedOut(b)
        case _                       => upstream(b)
    }

    command[SSE[PlainText]]("login") {
      exposeOn(cli)
      description("Log in to Xiaomi Cloud (activating both xiaomiio and miothealth sessions) via terminal QR code scan and persist to KV (mijia:state)")
      val region = param[Option[String]]("region", "Optional Xiaomi Cloud server region: cn (default), de, us, sg, ru or i2")
      handle { service.login(region.value) }
    }

    command[WhoamiResult]("loginToken") {
      exposeOn(cli)
      description("Verify and persist a Xiaomi passToken JSON payload (e.g. --body @file or --body -) into KV (mijia:state)")
      val input = body[LoginTokenRequest]("Xiaomi userId, passToken, optional cUserId and region") { logSkip() }
      handle { service.loginToken(input.value) }
    }

    command[LogoutResult]("logout") {
      exposeOn(cli)
      description("Clear the persisted Xiaomi Cloud session from KV (mijia:state)")
      handle { service.logout }
    }

    command[WhoamiResult]("whoami") {
      description("Inspect the authenticated Xiaomi Cloud account, region, dual-domain session status, home count and health profile summary")
      handle { service.whoami }
    }

    command[MijiaApiResponse]("api") {
      description("Send a raw RC4-encrypted request to Xiaomi IoT ('iot'), Mi Health ('health') or Mi Health App ('healthapp') with automatic 401 token refresh")
      val input = body[MijiaApiRequest]("Target domain ('iot', 'health' or 'healthapp'), path, HTTP method, optional data JSON, signPath and region") { logSkip() }
      handle { service.api(input.value) }
    }

    commands("home") {
      description("Inspect Mijia homes, shared families and room device assignments")
      command[Vector[HomeSummary]]("list") {
        description("List Mijia homes and rooms with assigned device counts")
        handle { service.homeList }
      }
    }

    commands("device") {
      description("Discover Mijia smart home & wearable devices, inspect MIoT-Spec-v2 schemas, and read/write properties or invoke actions")
      command[Vector[DeviceSummary]]("list") {
        description("List bound Mijia home, BLE and wearable devices (credentials omitted by default)")
        val homeId = param[Option[String]]("homeId", "Optional exact home ID filter")
        val room = param[Option[String]]("room", "Optional room name substring filter")
        val model = param[Option[String]]("model", "Optional device model substring filter (e.g. cuco.plug, yunmai.scales, watch)")
        val onlineOnly = param[Boolean]("onlineOnly", "Return only currently online devices") { default(false) }
        val keyword = param[Option[String]]("keyword", "Optional case-insensitive filter across name, model and did")
        handle { service.deviceList(homeId.value, room.value, model.value, onlineOnly.value, keyword.value) }
      }

      command[DeviceDetail]("get") {
        description("Inspect device metadata by did or exact device name; optionally include LAN token and BLE beaconKey")
        val target = param[String]("target", "Device did (e.g. 845681922, blt.3.xxx) or exact device name") { minLength(1) }
        val includeCredentials = param[Boolean]("includeCredentials", "Include sensitive LAN miIO token and BLE beaconKey") { default(false) }
        handle { service.deviceGet(target.value, includeCredentials.value) }
      }

      command[DeviceSpecResult]("spec") {
        description("Fetch and cache MIoT-Spec-v2 services, properties (siid/piid), actions and events by did, device name, model or spec URN")
        val target = param[String]("target", "Device did, exact device name, model (e.g. cuco.plug.v3) or miot-spec-v2 URN") { minLength(1) }
        handle { service.deviceSpec(target.value) }
      }

      command[Vector[PropValueResult]]("getProps") {
        description("Batch-read MIoT properties via shorthand {did, props: ['2.1']} or explicit {items: [{did, siid, piid}]}")
        val input = body[GetPropsRequest]("Target did (or name) with 'siid.piid' props array, or explicit items array")
        handle { service.deviceGetProps(input.value) }
      }

      command[Vector[PropWriteResult]]("setProps") {
        description("Batch-write MIoT device properties (subject to mijia.controlPolicy)")
        val input = body[SetPropsRequest]("Optional default did (or name) and non-empty items array of {did?, siid, piid, value}")
        handle { service.deviceSetProps(input.value) }
      }

      command[DeviceActionResult]("action") {
        description("Invoke a MIoT-Spec-v2 device action by did (or name), siid, aiid and input arguments (subject to mijia.controlPolicy)")
        val input = body[DeviceActionRequest]("Target did (or name), service siid, action aiid and optional 'in' arguments array")
        handle { service.deviceAction(input.value) }
      }
    }

    commands("scale") {
      description("Read Mijia Body Composition Scale (e.g. S400) multi-member profiles and full body metrics")
      command[Vector[ScaleMember]]("members") {
        description("List all scale members (primary account and household sub-members) with height, birth date and last weigh-in")
        handle { service.scaleMembers }
      }

      command[Vector[ScaleRecord]]("latest") {
        description("Read the latest weigh-in and body composition record for every scale member (or one specific member)")
        val user = param[Option[String]]("user", "Optional member name (e.g. 小狗) or accountId filter")
        val onlyWithBodyFat = param[Boolean]("onlyWithBodyFat", "Prefer each member's most recent measurement that includes BIA body-fat metrics") { default(true) }
        handle { service.scaleLatest(user.value, onlyWithBodyFat.value) }
      }

      command[Vector[ScaleRecord]]("records") {
        description("Query historical weigh-in and 25+ BIA body composition metrics with multi-member filtering and pagination")
        val user = param[Option[String]]("user", "Optional member name (e.g. 小狗) or accountId filter")
        val startTime = param[Option[Long]]("startTime", "Optional start Unix timestamp (seconds or milliseconds)")
        val endTime = param[Option[Long]]("endTime", "Optional end Unix timestamp (seconds or milliseconds)")
        val onlyWithBodyFat = param[Boolean]("onlyWithBodyFat", "Exclude weigh-only entries where bodyFatRate is missing/zero") { default(false) }
        val model = param[Option[String]]("model", "Optional scale model override (auto-detected from bound scale device when omitted)")
        val limit = param[Int]("limit", "Maximum records to return (1-200)") { default(20); minimum(1); maximum(200) }
        handle {
          service.scaleRecords(
            user = user.value,
            startTimeSec = startTime.value,
            endTimeSec = endTime.value,
            onlyWithBodyFat = onlyWithBodyFat.value,
            modelOpt = model.value,
            limit = limit.value
          )
        }
      }
    }

    commands("health") {
      description("Query Mi Fitness / Xiaomi Watch wearable health metrics (heart rate, resting HR, SpO2, sleep, stress, steps, daily reports and workouts)")
      command[HealthProfile]("profile") {
        description("Read the user's Mi Fitness physical profile (height, weight, max HR) and daily step/calorie/sleep goals")
        handle { service.healthProfile }
      }

      command[Vector[HealthRecord]]("latest") {
        description("Read the latest points across wearable health metrics (heart_rate, single_heart_rate, resting_heart_rate, spo2, stress, sleep, steps, calories)")
        val keys = param[Option[String]]("keys", "Optional comma-separated metric keys (defaults to heart_rate,single_heart_rate,resting_heart_rate,spo2,stress,sleep,steps,calories)")
        val sid = param[Option[String]]("sid", "Optional source device ID filter (e.g. watch did 843382229)")
        val perKeyLimit = param[Int]("perKeyLimit", "Maximum latest points per metric key (1-50)") { default(5); minimum(1); maximum(50) }
        handle { service.healthLatest(keys.value, sid.value, perKeyLimit.value) }
      }

      command[Vector[HealthRecord]]("series") {
        description("Query raw time-series points for one health metric key (automatically compensates Xiaomi Cloud's 2h first-bucket drop)")
        val key = param[String]("key", "Metric key (e.g. heart_rate, single_heart_rate, resting_heart_rate, spo2, stress, sleep, steps, calories, weight)") { minLength(1) }
        val startTime = param[Option[Long]]("startTime", "Optional start Unix timestamp (seconds or milliseconds; overrides days)")
        val endTime = param[Option[Long]]("endTime", "Optional end Unix timestamp (seconds or milliseconds; defaults to now)")
        val days = param[Int]("days", "Lookback window in days when startTime is omitted (1-365)") { default(7); minimum(1); maximum(365) }
        val sid = param[Option[String]]("sid", "Optional source device ID filter (e.g. watch did 843382229)")
        val limit = param[Int]("limit", "Maximum points to return in reverse chronological order (1-500)") { default(100); minimum(1); maximum(500) }
        handle { service.healthSeries(key.value, startTime.value, endTime.value, days.value, sid.value, limit.value) }
      }

      command[Vector[HealthDailyItem]]("daily") {
        description("Query aggregated daily health reports (e.g. heart_rate, sleep, spo2, stress, calories, valid_stand, intensity, or tag='daily_fitness' key='goal')")
        val key = param[String]("key", "Daily metric key (e.g. heart_rate, sleep, spo2, stress, calories, valid_stand, intensity, goal)") { minLength(1) }
        val tag = param[String]("tag", "Aggregation tag: daily_report (default), daily_fitness or daily_mark") { default("daily_report") }
        val startTime = param[Option[Long]]("startTime", "Optional start Unix timestamp")
        val endTime = param[Option[Long]]("endTime", "Optional end Unix timestamp")
        val days = param[Int]("days", "Lookback days when startTime is omitted (1-366)") { default(14); minimum(1); maximum(366) }
        val limit = param[Int]("limit", "Maximum daily summaries to return (1-366)") { default(30); minimum(1); maximum(366) }
        handle { service.healthDaily(key.value, tag.value, startTime.value, endTime.value, days.value, limit.value) }
      }

      command[Vector[WorkoutSummary]]("workouts") {
        description("List recorded workouts and sport sessions from Xiaomi wearables")
        val category = param[Option[String]]("category", "Optional sport category filter (e.g. outdoor_running, indoor_running, walking, swimming)")
        val startTime = param[Option[Long]]("startTime", "Optional start Unix timestamp")
        val endTime = param[Option[Long]]("endTime", "Optional end Unix timestamp")
        val days = param[Int]("days", "Lookback days when startTime is omitted (1-3650)") { default(30); minimum(1); maximum(3650) }
        val limit = param[Int]("limit", "Maximum workouts to return (1-100)") { default(20); minimum(1); maximum(100) }
        handle { service.healthWorkouts(category.value, startTime.value, endTime.value, days.value, limit.value) }
      }
    }
  }
