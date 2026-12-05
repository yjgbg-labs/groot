package groot.mijia

import framework.model.JsonModel
import framework.validation.*
import io.circe.{Codec, Json}
import java.util.Locale

final case class MijiaConfig(
    @httpUrl accountBase: String =
      sys.env.get("MIJIA_ACCOUNT_BASE").map(_.trim).filter(_.nonEmpty).getOrElse("https://account.xiaomi.com"),
    @httpUrl iotBase: String =
      sys.env.get("MIJIA_IOT_BASE").map(_.trim).filter(_.nonEmpty).getOrElse("https://api.io.mi.com/app"),
    @httpUrl healthBase: String =
      sys.env.get("MIJIA_HEALTH_BASE").map(_.trim).filter(_.nonEmpty).getOrElse("https://hlth.io.mi.com"),
    @httpUrl specBase: String =
      sys.env.get("MIJIA_SPEC_BASE").map(_.trim).filter(_.nonEmpty).getOrElse("https://miot-spec.org"),
    @contract[String](
      s => s != null && Set("cn", "de", "us", "sg", "ru", "i2").contains(s.trim.toLowerCase(Locale.ROOT)),
      "must be one of: cn, de, us, sg, ru, i2"
    )
    defaultRegion: String =
      sys.env.get("MIJIA_DEFAULT_REGION").map(_.trim.toLowerCase(Locale.ROOT)).filter(_.nonEmpty).getOrElse("cn"),
    @contract[String](
      s => s != null && Set("allow", "readonly").contains(s.trim.toLowerCase(Locale.ROOT)),
      "must be 'allow' or 'readonly'"
    )
    controlPolicy: String =
      sys.env.get("MIJIA_CONTROL_POLICY").map(_.trim.toLowerCase(Locale.ROOT)).filter(_.nonEmpty).getOrElse("allow"),
    @contract[String](
      s => s != null && (s.trim.isEmpty || Contracts.isHttpUrl(s)),
      "must be empty or an absolute http(s) proxy URL"
    )
    proxyUrl: String = sys.env.getOrElse("MIJIA_PROXY_URL", "").trim,
    @duration timeout: String = "25s",
    @range(1024L, 67108864L) maxJsonBytes: Int = 4 * 1024 * 1024
) derives JsonModel, Validator

final case class MijiaFailure(code: String, message: String) extends RuntimeException(message)

final case class StoredDomainSession(
    ssecurity: String,
    serviceToken: String,
    cUserId: Option[String] = None,
    updatedAt: Option[String] = None
) derives Codec.AsObject, JsonModel

final case class StoredMijiaState(
    userId: Option[String] = None,
    cUserId: Option[String] = None,
    passToken: Option[String] = None,
    region: String = "cn",
    deviceId: Option[String] = None,
    agent: Option[String] = None,
    nickname: Option[String] = None,
    iotSession: Option[StoredDomainSession] = None,
    healthSession: Option[StoredDomainSession] = None,
    updatedAt: Option[String] = None
) derives Codec.AsObject, JsonModel

final case class LoginTokenRequest(
    userId: String,
    passToken: String,
    cUserId: Option[String] = None,
    region: Option[String] = None
) derives JsonModel

final case class WhoamiResult(
    authenticated: Boolean,
    userId: String,
    nickname: Option[String] = None,
    region: String,
    iotReady: Boolean,
    healthReady: Boolean,
    controlPolicy: String,
    homesCount: Int = 0,
    heightCm: Option[Double] = None,
    latestWeightKg: Option[Double] = None,
    updatedAt: Option[String] = None
) derives JsonModel

final case class LogoutResult(
    loggedOut: Boolean,
    userId: Option[String] = None
) derives JsonModel

final case class MijiaApiRequest(
    domain: String = "iot",
    path: String,
    method: String = "POST",
    data: Option[Json] = None,
    signPath: Option[String] = None,
    region: Option[String] = None
) derives JsonModel

final case class MijiaApiResponse(
    domain: String,
    region: String,
    status: Int,
    body: Json
) derives JsonModel

final case class RoomInfo(
    id: String,
    name: String,
    dids: Vector[String] = Vector.empty
) derives Codec.AsObject, JsonModel

final case class HomeSummary(
    id: String,
    name: String,
    ownerUid: Long,
    shared: Boolean = false,
    address: Option[String] = None,
    didsCount: Int = 0,
    rooms: Vector[RoomInfo] = Vector.empty
) derives Codec.AsObject, JsonModel

final case class DeviceSummary(
    did: String,
    name: String,
    model: String,
    online: Boolean,
    mac: Option[String] = None,
    localIp: Option[String] = None,
    ssid: Option[String] = None,
    homeId: Option[String] = None,
    homeName: Option[String] = None,
    roomName: Option[String] = None,
    specType: Option[String] = None,
    firmwareVersion: Option[String] = None,
    isBle: Boolean = false,
    isHealth: Boolean = false,
    lastOnlineEpochSec: Option[Long] = None
) derives Codec.AsObject, JsonModel

final case class DeviceDetail(
    did: String,
    name: String,
    model: String,
    online: Boolean,
    pid: Option[Int] = None,
    mac: Option[String] = None,
    localIp: Option[String] = None,
    ssid: Option[String] = None,
    bssid: Option[String] = None,
    rssi: Option[Int] = None,
    homeId: Option[String] = None,
    homeName: Option[String] = None,
    roomName: Option[String] = None,
    specType: Option[String] = None,
    firmwareVersion: Option[String] = None,
    mcuVersion: Option[String] = None,
    isBle: Boolean = false,
    isHealth: Boolean = false,
    lastOnlineEpochSec: Option[Long] = None,
    token: Option[String] = None,
    bleBeaconKey: Option[String] = None
) derives Codec.AsObject, JsonModel

final case class SpecValueItem(
    value: Json,
    description: String
) derives Codec.AsObject, JsonModel

final case class SpecPropertyInfo(
    siid: Int,
    piid: Int,
    propType: String,
    description: String,
    format: String,
    access: Vector[String] = Vector.empty,
    unit: Option[String] = None,
    valueRange: Option[Vector[Json]] = None,
    valueList: Vector[SpecValueItem] = Vector.empty
) derives Codec.AsObject, JsonModel

final case class SpecActionInfo(
    siid: Int,
    aiid: Int,
    actionType: String,
    description: String,
    in: Vector[Int] = Vector.empty,
    out: Vector[Int] = Vector.empty
) derives Codec.AsObject, JsonModel

final case class SpecEventInfo(
    siid: Int,
    eiid: Int,
    eventType: String,
    description: String,
    arguments: Vector[Int] = Vector.empty
) derives Codec.AsObject, JsonModel

final case class SpecServiceInfo(
    siid: Int,
    serviceType: String,
    description: String,
    properties: Vector[SpecPropertyInfo] = Vector.empty,
    actions: Vector[SpecActionInfo] = Vector.empty,
    events: Vector[SpecEventInfo] = Vector.empty
) derives Codec.AsObject, JsonModel

final case class DeviceSpecResult(
    model: Option[String] = None,
    specType: String,
    description: String,
    services: Vector[SpecServiceInfo] = Vector.empty
) derives Codec.AsObject, JsonModel

final case class PropTarget(
    did: Option[String] = None,
    siid: Int,
    piid: Int
) derives JsonModel

final case class GetPropsRequest(
    did: Option[String] = None,
    props: Vector[String] = Vector.empty,
    items: Vector[PropTarget] = Vector.empty,
    datasource: Int = 1
) derives JsonModel

final case class PropValueResult(
    did: String,
    siid: Int,
    piid: Int,
    code: Int,
    value: Option[Json] = None,
    updateTimeEpochSec: Option[Long] = None
) derives JsonModel

final case class PropWriteItem(
    did: Option[String] = None,
    siid: Int,
    piid: Int,
    value: Json
) derives JsonModel

final case class SetPropsRequest(
    did: Option[String] = None,
    items: Vector[PropWriteItem]
) derives JsonModel

final case class PropWriteResult(
    did: String,
    siid: Int,
    piid: Int,
    code: Int
) derives JsonModel

final case class DeviceActionRequest(
    did: String,
    siid: Int,
    aiid: Int,
    in: Vector[Json] = Vector.empty
) derives JsonModel

final case class DeviceActionResult(
    did: String,
    siid: Int,
    aiid: Int,
    code: Int,
    out: Vector[Json] = Vector.empty
) derives JsonModel

final case class ScaleMember(
    accountId: String,
    uid: String,
    name: String,
    role: String,
    sex: String,
    heightCm: Option[Double] = None,
    birthDate: Option[String] = None,
    latestWeightKg: Option[Double] = None,
    lastWeighTime: Option[String] = None,
    lastWeighEpochMs: Option[Long] = None
) derives Codec.AsObject, JsonModel

final case class ScaleControlGuidance(
    standardWeightKg: Option[Double] = None,
    weightControlKg: Option[Double] = None,
    fatControlKg: Option[Double] = None,
    muscleControlKg: Option[Double] = None,
    whr: Option[Double] = None,
    fatFreeBodyKg: Option[Double] = None,
    moistureMassKg: Option[Double] = None,
    proteinMassKg: Option[Double] = None,
    boneRate: Option[Double] = None
) derives Codec.AsObject, JsonModel

final case class ScaleRecord(
    measuredAt: String,
    timestampMs: Long,
    accountId: String,
    userName: String,
    did: Option[String] = None,
    model: Option[String] = None,
    weightKg: Double,
    bmi: Option[Double] = None,
    bodyFatRate: Option[Double] = None,
    fatMassKg: Option[Double] = None,
    muscleMassKg: Option[Double] = None,
    muscleRate: Option[Double] = None,
    skeletalMuscleMassKg: Option[Double] = None,
    moistureRate: Option[Double] = None,
    proteinRate: Option[Double] = None,
    boneMassKg: Option[Double] = None,
    visceralFat: Option[Double] = None,
    basalMetabolismKcal: Option[Int] = None,
    bodyAge: Option[Int] = None,
    bodyScore: Option[Int] = None,
    heartRateBpm: Option[Int] = None,
    impedance50kHz: Option[Double] = None,
    impedance250kHz: Option[Double] = None,
    guidance: Option[ScaleControlGuidance] = None,
    reportFrom: Option[String] = None
) derives Codec.AsObject, JsonModel

final case class HealthProfile(
    userId: Long,
    name: Option[String] = None,
    sex: Option[String] = None,
    birth: Option[String] = None,
    age: Option[Int] = None,
    heightCm: Option[Double] = None,
    weightKg: Option[Double] = None,
    initialWeightKg: Option[Double] = None,
    maxHeartRateBpm: Option[Int] = None,
    dailyStepGoal: Option[Int] = None,
    dailyCalorieGoalKcal: Option[Int] = None,
    dailyActivityGoalMin: Option[Int] = None,
    dailySleepGoalMin: Option[Int] = None,
    region: Option[String] = None
) derives Codec.AsObject, JsonModel

final case class HealthRecord(
    key: String,
    sid: String,
    measuredAt: String,
    timestampSec: Long,
    updateTimeSec: Option[Long] = None,
    zoneOffsetSec: Option[Int] = None,
    zoneName: Option[String] = None,
    value: Json
) derives Codec.AsObject, JsonModel

final case class HealthDailyItem(
    date: String,
    timestampSec: Long,
    tag: String,
    key: String,
    sid: Option[String] = None,
    value: Json
) derives Codec.AsObject, JsonModel

final case class WorkoutSummary(
    id: Option[String] = None,
    sid: String,
    category: String,
    startTime: String,
    startEpochSec: Long,
    endEpochSec: Option[Long] = None,
    durationSec: Option[Int] = None,
    distanceMeters: Option[Double] = None,
    caloriesKcal: Option[Double] = None,
    avgHeartRateBpm: Option[Int] = None,
    maxHeartRateBpm: Option[Int] = None,
    steps: Option[Int] = None,
    value: Json
) derives Codec.AsObject, JsonModel
