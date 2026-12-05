package groot.mijia

import cats.effect.{IO, Ref, Resource}
import cats.effect.std.Mutex
import cats.syntax.all.*
import framework.rpc.{PlainText, SSE}
import fs2.Stream
import io.circe.{HCursor, Json}
import io.circe.parser.{decode, parse as parseJson}
import io.circe.syntax.*
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path, StandardCopyOption, StandardOpenOption}
import java.nio.file.attribute.PosixFilePermissions
import java.time.{Instant, LocalDate, ZoneId}
import java.util.Locale
import scala.concurrent.duration.*

final class MijiaService private (
    stateFile: Path,
    stateRef: Ref[IO, StoredMijiaState],
    specCacheRef: Ref[IO, Map[String, DeviceSpecResult]],
    mutex: Mutex[IO],
    val client: MijiaClient,
    val config: IO[MijiaConfig]
):
  import MijiaService.*

  private def modifyState(f: StoredMijiaState => StoredMijiaState): IO[StoredMijiaState] =
    mutex.lock.surround {
      for
        cur <- stateRef.get
        next = f(cur)
        _ <- writeDisk(stateFile, next) *> stateRef.set(next)
      yield next
    }

  private def enforceControlPolicy(cfg: MijiaConfig, actionDesc: String): IO[Unit] =
    if cfg.controlPolicy.trim.equalsIgnoreCase("readonly") then
      IO.raiseError(MijiaFailure("mijia_forbidden", s"Mijia $actionDesc blocked: mijia.controlPolicy is 'readonly' in application.conf"))
    else IO.unit

  private def requireAuthenticatedState: IO[StoredMijiaState] =
    stateRef.get.flatMap { st =>
      cleanOpt(st.userId) match
        case Some(_) if st.passToken.exists(_.trim.nonEmpty) || st.iotSession.isDefined || st.healthSession.isDefined =>
          IO.pure(st)
        case _ =>
          IO.raiseError(MijiaFailure("mijia_unauthenticated", "Not logged in to Xiaomi Cloud; run 'groot mijia login' in terminal"))
    }

  private def ensureDomainSession(domain: String, forceRefresh: Boolean): IO[(StoredMijiaState, StoredDomainSession)] =
    val isIot = domain.trim.equalsIgnoreCase("iot")
    val targetSid = if isIot then MijiaClient.SidIot else MijiaClient.SidHealth
    for
      st0 <- requireAuthenticatedState
      existing = if isIot then st0.iotSession else st0.healthSession
      result <- existing match
        case Some(sess) if !forceRefresh && sess.ssecurity.nonEmpty && sess.serviceToken.nonEmpty =>
          IO.pure((st0, sess))
        case _ =>
          mutex.lock.surround {
            for
              cur <- requireAuthenticatedState
              curSess = if isIot then cur.iotSession else cur.healthSession
              pair <- curSess match
                case Some(s) if !forceRefresh && s.ssecurity.nonEmpty && s.serviceToken.nonEmpty =>
                  IO.pure((cur, s))
                case _ =>
                  (cleanOpt(cur.userId), cleanOpt(cur.passToken)) match
                    case (Some(uid), Some(pt)) =>
                      val devId = cleanOpt(cur.deviceId).getOrElse(MijiaCrypto.randomDeviceId())
                      val ag = cleanOpt(cur.agent).getOrElse(MijiaCrypto.randomAgent())
                      for
                        exchanged <- client.exchangePassToken(uid, cur.cUserId, pt, targetSid, devId, ag)
                        now <- IO.realTimeInstant
                        newSess = StoredDomainSession(
                          ssecurity = exchanged.ssecurity,
                          serviceToken = exchanged.serviceToken,
                          cUserId = exchanged.cUserId.orElse(cur.cUserId),
                          updatedAt = Some(now.toString)
                        )
                        nextState = cur.copy(
                          userId = Some(exchanged.userId),
                          cUserId = exchanged.cUserId.orElse(cur.cUserId),
                          passToken = exchanged.passToken.orElse(cur.passToken),
                          deviceId = Some(devId),
                          agent = Some(ag),
                          iotSession = if isIot then Some(newSess) else cur.iotSession,
                          healthSession = if !isIot then Some(newSess) else cur.healthSession,
                          updatedAt = Some(now.toString)
                        )
                        _ <- writeDisk(stateFile, nextState) *> stateRef.set(nextState)
                      yield (nextState, newSess)
                    case _ =>
                      IO.raiseError(
                        MijiaFailure("mijia_unauthenticated", s"Missing Xiaomi passToken to refresh '$targetSid' session; run 'groot mijia login'")
                      )
            yield pair
          }
    yield result

  private def callDomain(
      domain: String,
      method: String,
      path: String,
      dataObj: Option[Json] = None,
      signPathOverride: Option[String] = None,
      regionOverride: Option[String] = None,
      allowAuthReplay: Boolean = true
  ): IO[(Int, Json)] =
    for
      cfg <- config
      (st0, sess0) <- ensureDomainSession(domain, forceRefresh = false)
      reg = cleanOpt(regionOverride).map(MijiaClient.normalizeRegion).getOrElse(MijiaClient.normalizeRegion(st0.region.nn))
      ag = cleanOpt(st0.agent).getOrElse(MijiaCrypto.randomAgent())
      uid = st0.userId.getOrElse("")
      firstTry <- client.callEncrypted(domain, reg, method, path, dataObj, signPathOverride, sess0, uid, st0.cUserId, ag).attempt
      out <- firstTry match
        case Right(ok) => IO.pure(ok)
        case Left(MijiaFailure("mijia_unauthenticated", _)) if allowAuthReplay && st0.passToken.exists(_.trim.nonEmpty) =>
          for
            (st1, sess1) <- ensureDomainSession(domain, forceRefresh = true)
            uid1 = st1.userId.getOrElse(uid)
            ag1 = cleanOpt(st1.agent).getOrElse(ag)
            retried <- client.callEncrypted(domain, reg, method, path, dataObj, signPathOverride, sess1, uid1, st1.cUserId, ag1)
          yield retried
        case Left(err) => IO.raiseError(err)
    yield out

  private def callIotChecked(path: String, dataObj: Json, regionOverride: Option[String] = None, allowReplay: Boolean = true): IO[Json] =
    callDomain("iot", "POST", path, Some(dataObj), regionOverride = regionOverride, allowAuthReplay = allowReplay).flatMap { (_, json) =>
      val code = json.hcursor.get[Int]("code").getOrElse(0)
      if code == 0 then IO.pure(json)
      else
        val msg = json.hcursor.get[String]("message").orElse(json.hcursor.get[String]("desc")).getOrElse(s"code=$code")
        code match
          case -2 | -6 | -8 => IO.raiseError(MijiaFailure("invalid_mijia", s"Xiaomi IoT rejected parameters ($code): $msg"))
          case -401 | 2     => IO.raiseError(MijiaFailure("mijia_unauthenticated", s"Xiaomi IoT unauthorized ($code): $msg"))
          case -403         => IO.raiseError(MijiaFailure("mijia_forbidden", s"Xiaomi IoT permission denied ($code): $msg"))
          case -704220043   => IO.raiseError(MijiaFailure("mijia_timeout", s"Device offline or unreachable ($code): $msg"))
          case _            => IO.raiseError(MijiaFailure("mijia_upstream", s"Xiaomi IoT error ($code): $msg"))
    }

  private def callHealthChecked(
      subpath: String,
      dataObj: Option[Json],
      method: String = "GET",
      domain: String = "health",
      regionOverride: Option[String] = None
  ): IO[Json] =
    callDomain(domain, method, subpath, dataObj, regionOverride = regionOverride).flatMap { (_, json) =>
      val code = json.hcursor.get[Int]("code").getOrElse(0)
      if code == 0 then IO.pure(json)
      else
        val msg = json.hcursor.get[String]("message").getOrElse(s"code=$code")
        code match
          case 2 | 401 => IO.raiseError(MijiaFailure("mijia_unauthenticated", s"Mi Health unauthorized ($code): $msg"))
          case -8 | 400 => IO.raiseError(MijiaFailure("invalid_mijia", s"Mi Health invalid request ($code): $msg"))
          case _ => IO.raiseError(MijiaFailure("mijia_upstream", s"Mi Health error ($code): $msg"))
    }

  // --- Login / Logout / Whoami / Raw API ---

  def login(regionOpt: Option[String]): IO[SSE[PlainText]] =
    for
      cfg <- config
      reg <- IO(cleanOpt(regionOpt).map(MijiaClient.normalizeRegion).getOrElse(MijiaClient.normalizeRegion(cfg.defaultRegion)))
      challenge <- client.startQrLogin
      qrLines = challenge.qrAscii match
        case Some(art) =>
          List(
            "Scan the QR code below with the Mi Home (米家) App:",
            art,
            s"Or open authorization URL in browser: ${challenge.loginUrl}",
            s"Waiting for confirmation (region=$reg, expires in ${challenge.timeoutSec}s, Ctrl+C to cancel)..."
          )
        case None =>
          List(
            s"Open authorization URL in browser or scan QR image: ${challenge.loginUrl}",
            s"QR image URL: ${challenge.qrImageUrl}",
            s"Waiting for confirmation (region=$reg, expires in ${challenge.timeoutSec}s, Ctrl+C to cancel)..."
          )
      promptStream = Stream.emits(qrLines.map(PlainText(_)))
      finishStream = Stream.eval {
        for
          start <- IO.realTimeInstant
          deadline = start.plusSeconds(challenge.timeoutSec.toLong)
          iotAuth <- pollUntilQrAuthorized(challenge, deadline)
          now <- IO.realTimeInstant
          iotSess = StoredDomainSession(
            ssecurity = iotAuth.ssecurity,
            serviceToken = iotAuth.serviceToken,
            cUserId = iotAuth.cUserId,
            updatedAt = Some(now.toString)
          )
          hlthSessOpt <- iotAuth.passToken match
            case Some(pt) =>
              client
                .exchangePassToken(iotAuth.userId, iotAuth.cUserId, pt, MijiaClient.SidHealth, challenge.deviceId, challenge.agent)
                .map(h =>
                  Some(
                    StoredDomainSession(
                      ssecurity = h.ssecurity,
                      serviceToken = h.serviceToken,
                      cUserId = h.cUserId.orElse(iotAuth.cUserId),
                      updatedAt = Some(now.toString)
                    )
                  )
                )
                .handleError(_ => None)
            case None => IO.pure(None)
          stored = StoredMijiaState(
            userId = Some(iotAuth.userId),
            cUserId = hlthSessOpt.flatMap(_.cUserId).orElse(iotAuth.cUserId),
            passToken = iotAuth.passToken,
            region = reg,
            deviceId = Some(challenge.deviceId),
            agent = Some(challenge.agent),
            iotSession = Some(iotSess),
            healthSession = hlthSessOpt,
            updatedAt = Some(now.toString)
          )
          _ <- modifyState(_ => stored)
          who <- whoami.handleError(_ =>
            WhoamiResult(
              authenticated = true,
              userId = iotAuth.userId,
              region = reg,
              iotReady = true,
              healthReady = hlthSessOpt.isDefined,
              controlPolicy = cfg.controlPolicy,
              updatedAt = Some(now.toString)
            )
          )
        yield PlainText(
          s"✓ Logged in to Xiaomi Cloud (userId=${who.userId}${who.nickname.fold("")(n => s", name=$n")}, region=${who.region}, iot=${who.iotReady}, health=${who.healthReady}, homes=${who.homesCount})"
        )
      }
    yield SSE(promptStream ++ finishStream)

  private def pollUntilQrAuthorized(challenge: QrLoginChallenge, deadline: Instant): IO[PassportAuthTokens] =
    IO.realTimeInstant.flatMap { now =>
      if !now.isBefore(deadline) then
        IO.raiseError(MijiaFailure("mijia_timeout", "Xiaomi QR code login timed out before confirmation"))
      else
        client.pollQrOnce(challenge).flatMap {
          case Some(tokens) => IO.pure(tokens)
          case None         => IO.sleep(400.millis) *> pollUntilQrAuthorized(challenge, deadline)
        }
    }

  def loginToken(req: LoginTokenRequest): IO[WhoamiResult] =
    val uid = req.userId.trim
    val pt = req.passToken.trim
    if uid.isEmpty || pt.isEmpty then
      IO.raiseError(MijiaFailure("invalid_mijia", "userId and passToken must not be empty"))
    else
      for
        cfg <- config
        reg <- IO(cleanOpt(req.region).map(MijiaClient.normalizeRegion).getOrElse(MijiaClient.normalizeRegion(cfg.defaultRegion)))
        devId = MijiaCrypto.randomDeviceId()
        ag = MijiaCrypto.randomAgent()
        iotAuth <- client.exchangePassToken(uid, cleanOpt(req.cUserId), pt, MijiaClient.SidIot, devId, ag)
        effectivePt = iotAuth.passToken.getOrElse(pt)
        hlthAuthOpt <- client
          .exchangePassToken(iotAuth.userId, iotAuth.cUserId.orElse(cleanOpt(req.cUserId)), effectivePt, MijiaClient.SidHealth, devId, ag)
          .map(Some(_))
          .handleError(_ => None)
        now <- IO.realTimeInstant
        iotSess = StoredDomainSession(iotAuth.ssecurity, iotAuth.serviceToken, iotAuth.cUserId, Some(now.toString))
        hlthSess = hlthAuthOpt.map(h => StoredDomainSession(h.ssecurity, h.serviceToken, h.cUserId.orElse(iotAuth.cUserId), Some(now.toString)))
        stored = StoredMijiaState(
          userId = Some(iotAuth.userId),
          cUserId = hlthSess.flatMap(_.cUserId).orElse(iotAuth.cUserId).orElse(cleanOpt(req.cUserId)),
          passToken = hlthAuthOpt.flatMap(_.passToken).orElse(iotAuth.passToken).orElse(Some(pt)),
          region = reg,
          deviceId = Some(devId),
          agent = Some(ag),
          iotSession = Some(iotSess),
          healthSession = hlthSess,
          updatedAt = Some(now.toString)
        )
        _ <- modifyState(_ => stored)
        who <- whoami
      yield who

  def logout: IO[LogoutResult] =
    for
      prev <- stateRef.get
      _ <- modifyState(_ => StoredMijiaState())
    yield LogoutResult(loggedOut = prev.userId.isDefined, userId = prev.userId)

  def whoami: IO[WhoamiResult] =
    for
      cfg <- config
      st <- requireAuthenticatedState
      homesOpt <- homeList.map(Some(_)).handleError(_ => None)
      hlthProfOpt <- healthProfile.map(Some(_)).handleError(_ => None)
      scaleMembersOpt <- scaleMembers.map(Some(_)).handleError(_ => None)
      stLatest <- stateRef.get
      uid = stLatest.userId.getOrElse("")
      mainScaleName = scaleMembersOpt.flatMap(_.find(_.accountId == uid).map(_.name)).filter(_.nonEmpty)
      nick = mainScaleName.orElse(hlthProfOpt.flatMap(_.name).filter(n => n.nonEmpty && n != uid)).orElse(stLatest.nickname)
      _ <- if nick.isDefined && nick != stLatest.nickname then modifyState(_.copy(nickname = nick)).void else IO.unit
    yield WhoamiResult(
      authenticated = true,
      userId = uid,
      nickname = nick,
      region = stLatest.region,
      iotReady = stLatest.iotSession.isDefined || stLatest.passToken.isDefined,
      healthReady = stLatest.healthSession.isDefined || stLatest.passToken.isDefined,
      controlPolicy = cfg.controlPolicy,
      homesCount = homesOpt.map(_.size).getOrElse(0),
      heightCm = hlthProfOpt.flatMap(_.heightCm),
      latestWeightKg = hlthProfOpt.flatMap(_.weightKg),
      updatedAt = stLatest.updatedAt
    )

  def api(req: MijiaApiRequest): IO[MijiaApiResponse] =
    val dom = req.domain.trim.toLowerCase(Locale.ROOT)
    val cleanPath = req.path.trim
    if cleanPath.isEmpty then IO.raiseError(MijiaFailure("invalid_mijia", "API path must not be empty"))
    else
      for
        st <- requireAuthenticatedState
        reg = cleanOpt(req.region).map(MijiaClient.normalizeRegion).getOrElse(MijiaClient.normalizeRegion(st.region))
        (status, json) <- callDomain(
          domain = dom,
          method = req.method,
          path = cleanPath,
          dataObj = req.data,
          signPathOverride = cleanOpt(req.signPath),
          regionOverride = Some(reg)
        )
      yield MijiaApiResponse(domain = dom, region = reg, status = status, body = json)

  // --- Homes & Devices ---

  def homeList: IO[Vector[HomeSummary]] =
    for
      st <- requireAuthenticatedState
      ownUid = st.userId.flatMap(_.toLongOption).getOrElse(0L)
      homesJson <- callIotChecked(
        "/v2/homeroom/gethome",
        Json.obj(
          "fg" -> Json.True,
          "fetch_share" -> Json.True,
          "fetch_share_dev" -> Json.True,
          "limit" -> Json.fromInt(300),
          "app_ver" -> Json.fromInt(7)
        )
      )
      ownHomes = homesJson.hcursor.downField("result").downField("homelist").focus.flatMap(_.asArray).getOrElse(Vector.empty).map { h =>
        val c = h.hcursor
        val rooms = c.downField("roomlist").focus.flatMap(_.asArray).getOrElse(Vector.empty).map { r =>
          val rc = r.hcursor
          val dids = rc.downField("dids").focus.flatMap(_.asArray).getOrElse(Vector.empty).flatMap(_.asString)
          RoomInfo(id = strOrLong(rc, "id"), name = rc.get[String]("name").getOrElse(""), dids = dids)
        }
        val rootDids = c.downField("dids").focus.flatMap(_.asArray).getOrElse(Vector.empty).flatMap(_.asString)
        val totalDids = (rootDids ++ rooms.flatMap(_.dids)).distinct.size
        HomeSummary(
          id = strOrLong(c, "id"),
          name = c.get[String]("name").getOrElse(""),
          ownerUid = c.get[Long]("uid").getOrElse(ownUid),
          shared = c.get[Int]("shareflag").getOrElse(0) != 0,
          address = c.get[String]("address").toOption.map(_.trim).filter(_.nonEmpty),
          didsCount = totalDids,
          rooms = rooms
        )
      }
      cntJsonOpt <- callIotChecked(
        "/v2/user/get_device_cnt",
        Json.obj("fetch_own" -> Json.True, "fetch_share" -> Json.True)
      ).map(Some(_)).handleError(_ => None)
      sharedHomes = cntJsonOpt
        .flatMap(_.hcursor.downField("result").downField("share").downField("share_family").focus.flatMap(_.asArray))
        .getOrElse(Vector.empty)
        .flatMap { sf =>
          val sc = sf.hcursor
          val hid = strOrLong(sc, "home_id")
          if hid.isEmpty || ownHomes.exists(_.id == hid) then None
          else
            Some(
              HomeSummary(
                id = hid,
                name = sc.get[String]("name").getOrElse(s"Shared Home $hid"),
                ownerUid = sc.get[Long]("home_owner").getOrElse(0L),
                shared = true
              )
            )
        }
    yield ownHomes ++ sharedHomes

  private final case class RawDeviceRecord(
      json: Json,
      homeId: Option[String],
      homeName: Option[String],
      roomName: Option[String]
  )

  private def fetchAllRawDevices: IO[Vector[RawDeviceRecord]] =
    for
      homes <- homeList
      roomMap = homes.flatMap { h =>
        h.rooms.flatMap(r => r.dids.map(did => did -> (h.id, h.name, Some(r.name)))) ++
          Vector.empty
      }.toMap
      byDidRef <- Ref.of[IO, Map[String, RawDeviceRecord]](Map.empty)
      _ <- homes.traverse_ { h =>
        val hidLong = h.id.toLongOption.getOrElse(0L)
        if hidLong <= 0L then IO.unit
        else
          callIotChecked(
            "/v2/home/home_device_list",
            Json.obj(
              "home_owner" -> Json.fromLong(h.ownerUid),
              "home_id" -> Json.fromLong(hidLong),
              "limit" -> Json.fromInt(200),
              "get_split_device" -> Json.True,
              "support_smart_home" -> Json.True
            )
          ).flatMap { res =>
            val arr = res.hcursor.downField("result").downField("device_info").focus.flatMap(_.asArray).getOrElse(Vector.empty)
            byDidRef.update { cur =>
              arr.foldLeft(cur) { (acc, d) =>
                val did = d.hcursor.get[String]("did").getOrElse("")
                if did.isEmpty then acc
                else
                  val rName = roomMap.get(did).flatMap(_._3)
                  acc.updated(did, RawDeviceRecord(d, Some(h.id), Some(h.name), rName))
              }
            }
          }.handleError(_ => ())
      }
      _ <- callIotChecked(
        "/home/device_list",
        Json.obj(
          "getVirtualModel" -> Json.True,
          "getHuamiDevices" -> Json.fromInt(1),
          "get_split_device" -> Json.True,
          "support_smart_home" -> Json.True
        )
      ).flatMap { res =>
        val arr = res.hcursor.downField("result").downField("list").focus.flatMap(_.asArray).getOrElse(Vector.empty)
        byDidRef.update { cur =>
          arr.foldLeft(cur) { (acc, d) =>
            val did = d.hcursor.get[String]("did").getOrElse("")
            if did.isEmpty || acc.contains(did) then acc
            else
              val (hidOpt, hNameOpt, rNameOpt) = roomMap.get(did) match
                case Some((hid, hname, rname)) => (Some(hid), Some(hname), rname)
                case None                      => (None, None, None)
              acc.updated(did, RawDeviceRecord(d, hidOpt, hNameOpt, rNameOpt))
          }
        }
      }.handleError(_ => ())
      finalMap <- byDidRef.get
    yield finalMap.values.toVector.sortBy(r => (r.homeName.getOrElse("~"), r.roomName.getOrElse("~"), r.json.hcursor.get[String]("name").getOrElse("")))

  private def toDeviceSummary(rec: RawDeviceRecord): DeviceSummary =
    val c = rec.json.hcursor
    val extra = c.downField("extra")
    val did = c.get[String]("did").getOrElse("")
    val model = c.get[String]("model").getOrElse("")
    DeviceSummary(
      did = did,
      name = c.get[String]("name").getOrElse(did),
      model = model,
      online = c.get[Boolean]("isOnline").getOrElse(false),
      mac = cleanStrOpt(c, "mac"),
      localIp = cleanStrOpt(c, "localip"),
      ssid = cleanStrOpt(c, "ssid"),
      homeId = rec.homeId,
      homeName = rec.homeName,
      roomName = rec.roomName,
      specType = cleanStrOpt(c, "spec_type"),
      firmwareVersion = cleanStrOpt(extra, "fw_version"),
      isBle = did.startsWith("blt.") || intOpt(c, "pid").contains(6),
      isHealth = intOpt(extra, "is_health").contains(1) || model.contains(".scales.") || model.contains(".watch."),
      lastOnlineEpochSec = longOpt(c, "last_online")
    )

  def deviceList(
      homeId: Option[String],
      room: Option[String],
      model: Option[String],
      onlineOnly: Boolean,
      keyword: Option[String]
  ): IO[Vector[DeviceSummary]] =
    fetchAllRawDevices.map { rawList =>
      val hFilter = cleanOpt(homeId)
      val rFilter = cleanOpt(room).map(_.toLowerCase(Locale.ROOT))
      val mFilter = cleanOpt(model).map(_.toLowerCase(Locale.ROOT))
      val kwFilter = cleanOpt(keyword).map(_.toLowerCase(Locale.ROOT))
      rawList
        .map(toDeviceSummary)
        .filter { d =>
          hFilter.forall(h => d.homeId.contains(h)) &&
          rFilter.forall(r => d.roomName.exists(_.toLowerCase(Locale.ROOT).contains(r))) &&
          mFilter.forall(m => d.model.toLowerCase(Locale.ROOT).contains(m)) &&
          (!onlineOnly || d.online) &&
          kwFilter.forall(kw =>
            d.name.toLowerCase(Locale.ROOT).contains(kw) ||
              d.model.toLowerCase(Locale.ROOT).contains(kw) ||
              d.did.toLowerCase(Locale.ROOT).contains(kw)
          )
        }
    }

  private def resolveRawDevice(target: String): IO[RawDeviceRecord] =
    val q = target.trim
    if q.isEmpty then IO.raiseError(MijiaFailure("invalid_mijia", "Device target (did or name) must not be empty"))
    else
      fetchAllRawDevices.flatMap { all =>
        all
          .find(_.json.hcursor.get[String]("did").toOption.contains(q))
          .orElse(all.find(_.json.hcursor.get[String]("name").toOption.exists(_.trim.equalsIgnoreCase(q)))) match
          case Some(found) => IO.pure(found)
          case None        => IO.raiseError(MijiaFailure("mijia_not_found", s"Mijia device '$q' not found"))
      }

  private def resolveDid(didOrName: String): IO[String] =
    val q = didOrName.trim
    if q.isEmpty then IO.raiseError(MijiaFailure("invalid_mijia", "Device did must not be empty"))
    else if q.forall(_.isDigit) || q.startsWith("blt.") || q.startsWith("lumi.") || q.startsWith("ir.") || q.startsWith("group.") then
      IO.pure(q)
    else resolveRawDevice(q).map(_.json.hcursor.get[String]("did").getOrElse(q))

  def deviceGet(target: String, includeCredentials: Boolean): IO[DeviceDetail] =
    for
      rec <- resolveRawDevice(target)
      c = rec.json.hcursor
      extra = c.downField("extra")
      did = c.get[String]("did").getOrElse("")
      model = c.get[String]("model").getOrElse("")
      isBle = did.startsWith("blt.") || intOpt(c, "pid").contains(6)
      bleKeyOpt <-
        if includeCredentials && (isBle || model.contains("scale")) then
          callIotChecked("/v2/device/blt_get_beaconkey", Json.obj("did" -> Json.fromString(did), "pdid" -> Json.fromInt(1)))
            .map(_.hcursor.downField("result").get[String]("beaconkey").toOption.map(_.trim).filter(_.nonEmpty))
            .handleError(_ => None)
        else IO.pure(None)
      tokenOpt = if includeCredentials then cleanStrOpt(c, "token") else None
    yield DeviceDetail(
      did = did,
      name = c.get[String]("name").getOrElse(did),
      model = model,
      online = c.get[Boolean]("isOnline").getOrElse(false),
      pid = intOpt(c, "pid"),
      mac = cleanStrOpt(c, "mac"),
      localIp = cleanStrOpt(c, "localip"),
      ssid = cleanStrOpt(c, "ssid"),
      bssid = cleanStrOpt(c, "bssid"),
      rssi = intOpt(c, "rssi"),
      homeId = rec.homeId,
      homeName = rec.homeName,
      roomName = rec.roomName,
      specType = cleanStrOpt(c, "spec_type"),
      firmwareVersion = cleanStrOpt(extra, "fw_version"),
      mcuVersion = cleanStrOpt(extra, "mcu_version"),
      isBle = isBle,
      isHealth = intOpt(extra, "is_health").contains(1) || model.contains(".scales.") || model.contains(".watch."),
      lastOnlineEpochSec = longOpt(c, "last_online"),
      token = tokenOpt,
      bleBeaconKey = bleKeyOpt
    )

  def deviceSpec(target: String): IO[DeviceSpecResult] =
    val q = target.trim
    if q.isEmpty then IO.raiseError(MijiaFailure("invalid_mijia", "Spec target (did, device name, model or urn) must not be empty"))
    else
      for
        (modelOpt, urn) <-
          if q.startsWith("urn:miot-spec") then IO.pure((None, q))
          else
            resolveRawDevice(q).attempt.flatMap {
              case Right(rec) =>
                val c = rec.json.hcursor
                val m = cleanStrOpt(c, "model")
                cleanStrOpt(c, "spec_type") match
                  case Some(st) => IO.pure((m, st))
                  case None =>
                    m match
                      case Some(mod) => client.resolveLatestSpecUrnForModel(mod).map(u => (Some(mod), u))
                      case None      => IO.raiseError(MijiaFailure("mijia_not_found", s"Device '$q' has no spec_type or model"))
              case Left(_) if q.contains(".") && q.count(_ == '.') >= 2 =>
                client.resolveLatestSpecUrnForModel(q).map(u => (Some(q), u))
              case Left(err) => IO.raiseError(err)
            }
        cached <- specCacheRef.get.map(_.get(urn))
        spec <- cached match
          case Some(hit) => IO.pure(if hit.model.isDefined then hit else hit.copy(model = modelOpt))
          case None =>
            for
              raw <- client.fetchMiotSpecInstance(urn)
              parsed = parseDeviceSpec(raw, urn, modelOpt)
              _ <- specCacheRef.update(_.updated(urn, parsed))
            yield parsed
      yield spec

  def deviceGetProps(req: GetPropsRequest): IO[Vector[PropValueResult]] =
    for
      defaultDidOpt <- cleanOpt(req.did).traverse(resolveDid)
      parsedShort <- req.props.traverse { rawProp =>
        val parts = rawProp.trim.split('.')
        if parts.length == 2 && parts(0).forall(_.isDigit) && parts(1).forall(_.isDigit) then
          defaultDidOpt match
            case Some(d) => IO.pure((d, parts(0).toInt, parts(1).toInt))
            case None    => IO.raiseError(MijiaFailure("invalid_mijia", s"Property '${rawProp.trim}' requires top-level 'did'"))
        else IO.raiseError(MijiaFailure("invalid_mijia", s"Invalid property coordinate '$rawProp' (expected '<siid>.<piid>', e.g. '2.1')"))
      }
      parsedExplicit <- req.items.traverse { item =>
        cleanOpt(item.did).traverse(resolveDid).flatMap { dOpt =>
          dOpt.orElse(defaultDidOpt) match
            case Some(d) if item.siid > 0 && item.piid > 0 => IO.pure((d, item.siid, item.piid))
            case None => IO.raiseError(MijiaFailure("invalid_mijia", "Each item in getProps requires 'did' (either on the item or top-level)"))
            case _    => IO.raiseError(MijiaFailure("invalid_mijia", "siid and piid must be positive integers"))
        }
      }
      targets = (parsedShort ++ parsedExplicit).distinct
      _ <- if targets.isEmpty then IO.raiseError(MijiaFailure("invalid_mijia", "Provide at least one property in 'props' or 'items'"))
      else if targets.size > 50 then IO.raiseError(MijiaFailure("invalid_mijia", "Cannot query more than 50 properties in one request"))
      else IO.unit
      paramsJson = Json.fromValues(
        targets.map((d, s, p) => Json.obj("did" -> Json.fromString(d), "siid" -> Json.fromInt(s), "piid" -> Json.fromInt(p)))
      )
      res <- callIotChecked("/miotspec/prop/get", Json.obj("params" -> paramsJson, "datasource" -> Json.fromInt(req.datasource)))
      arr = res.hcursor.downField("result").focus.flatMap(_.asArray).getOrElse(Vector.empty)
    yield arr.map { j =>
      val c = j.hcursor
      PropValueResult(
        did = c.get[String]("did").getOrElse(""),
        siid = c.get[Int]("siid").getOrElse(0),
        piid = c.get[Int]("piid").getOrElse(0),
        code = c.get[Int]("code").getOrElse(0),
        value = c.downField("value").focus.filterNot(_.isNull),
        updateTimeEpochSec = longOpt(c, "updateTime").filter(_ > 0L)
      )
    }

  def deviceSetProps(req: SetPropsRequest): IO[Vector[PropWriteResult]] =
    for
      cfg <- config
      _ <- enforceControlPolicy(cfg, "device.setProps")
      _ <- if req.items.isEmpty then IO.raiseError(MijiaFailure("invalid_mijia", "items must not be empty"))
      else if req.items.size > 50 then IO.raiseError(MijiaFailure("invalid_mijia", "Cannot set more than 50 properties in one request"))
      else IO.unit
      defaultDidOpt <- cleanOpt(req.did).traverse(resolveDid)
      resolvedItems <- req.items.traverse { item =>
        cleanOpt(item.did).traverse(resolveDid).flatMap { dOpt =>
          dOpt.orElse(defaultDidOpt) match
            case Some(d) if item.siid > 0 && item.piid > 0 =>
              IO.pure(Json.obj("did" -> Json.fromString(d), "siid" -> Json.fromInt(item.siid), "piid" -> Json.fromInt(item.piid), "value" -> item.value))
            case None => IO.raiseError(MijiaFailure("invalid_mijia", "Each item in setProps requires 'did'"))
            case _    => IO.raiseError(MijiaFailure("invalid_mijia", "siid and piid must be positive integers"))
        }
      }
      res <- callIotChecked("/miotspec/prop/set", Json.obj("params" -> Json.fromValues(resolvedItems)))
      arr = res.hcursor.downField("result").focus.flatMap(_.asArray).getOrElse(Vector.empty)
    yield arr.map { j =>
      val c = j.hcursor
      PropWriteResult(
        did = c.get[String]("did").getOrElse(""),
        siid = c.get[Int]("siid").getOrElse(0),
        piid = c.get[Int]("piid").getOrElse(0),
        code = c.get[Int]("code").getOrElse(0)
      )
    }

  def deviceAction(req: DeviceActionRequest): IO[DeviceActionResult] =
    for
      cfg <- config
      _ <- enforceControlPolicy(cfg, "device.action")
      _ <- if req.siid <= 0 || req.aiid <= 0 then IO.raiseError(MijiaFailure("invalid_mijia", "siid and aiid must be positive integers"))
      else IO.unit
      did <- resolveDid(req.did)
      paramObj = Json.obj(
        "did" -> Json.fromString(did),
        "siid" -> Json.fromInt(req.siid),
        "aiid" -> Json.fromInt(req.aiid),
        "in" -> Json.fromValues(req.in)
      )
      res <- callIotChecked("/miotspec/action", Json.obj("params" -> paramObj))
      rc = res.hcursor.downField("result")
    yield DeviceActionResult(
      did = rc.get[String]("did").getOrElse(did),
      siid = rc.get[Int]("siid").getOrElse(req.siid),
      aiid = rc.get[Int]("aiid").getOrElse(req.aiid),
      code = rc.get[Int]("code").getOrElse(0),
      out = rc.downField("out").focus.flatMap(_.asArray).getOrElse(Vector.empty)
    )

  // --- Body Composition Scale (Multi-Member via eco/api_proxy) ---

  private def callEcoScaleProxy(ecoApi: String, innerParams: Option[Json]): IO[Json] =
    val outer = innerParams match
      case Some(p) => Json.obj("eco_api" -> Json.fromString(ecoApi), "params" -> Json.fromString(p.noSpaces))
      case None    => Json.obj("eco_api" -> Json.fromString(ecoApi))
    callHealthChecked("eco/api_proxy", Some(outer), method = "POST").flatMap { res =>
      val respStr = res.hcursor.downField("result").get[String]("resp").getOrElse("")
      if respStr.trim.isEmpty then IO.raiseError(MijiaFailure("mijia_upstream", s"Empty eco/api_proxy response for $ecoApi"))
      else
        IO.fromEither(parseJson(respStr))
          .adaptError(e => MijiaFailure("mijia_upstream", s"Invalid JSON inside eco/api_proxy ($ecoApi): ${e.getMessage}"))
          .flatMap { inner =>
            val code = inner.hcursor.get[Int]("code").getOrElse(0)
            if code == 0 then IO.pure(inner.hcursor.downField("result").focus.getOrElse(Json.Null))
            else
              val msg = inner.hcursor.get[String]("message").getOrElse(s"code=$code")
              IO.raiseError(MijiaFailure("mijia_upstream", s"Scale eco API '$ecoApi' failed ($code): $msg"))
          }
    }

  def scaleMembers: IO[Vector[ScaleMember]] =
    callEcoScaleProxy("eco/scale/account/list", None).map { res =>
      res.asArray.getOrElse(Vector.empty).map { m =>
        val c = m.hcursor
        val t = intOpt(c, "type").getOrElse(2)
        val sexRaw = strOrLong(c, "sex")
        val sexLabel = sexRaw match
          case "1" | "male"   => "male"
          case "2" | "female" => "female"
          case other          => other
        val birthRaw = cleanStrOpt(c, "birth")
        val birthDate = birthRaw.map { b =>
          b.toLongOption match
            case Some(ms) => Instant.ofEpochMilli(ms).atZone(ShanghaiZone).toLocalDate.toString
            case None     => b
        }
        val updMs = longOpt(c, "weightUpdateTime").filter(_ > 0L)
        ScaleMember(
          accountId = strOrLong(c, "accountId"),
          uid = strOrLong(c, "uid"),
          name = c.get[String]("name").getOrElse(""),
          role = if t == 1 then "primary" else "member",
          sex = sexLabel,
          heightCm = doubleOpt(c, "height"),
          birthDate = birthDate,
          latestWeightKg = doubleOpt(c, "weightTarget"),
          lastWeighTime = updMs.map(ms => Instant.ofEpochMilli(ms).atZone(ShanghaiZone).toOffsetDateTime.toString),
          lastWeighEpochMs = updMs
        )
      }
    }

  private def resolveScaleModel(explicitModel: Option[String]): IO[String] =
    cleanOpt(explicitModel) match
      case Some(m) => IO.pure(m)
      case None =>
        fetchAllRawDevices
          .map { devs =>
            devs.iterator
              .flatMap(_.json.hcursor.get[String]("model").toOption)
              .find(m => m.contains(".scales.") || m.contains("scale"))
              .getOrElse(DefaultScaleModel)
          }
          .handleError(_ => DefaultScaleModel)

  def scaleRecords(
      user: Option[String],
      startTimeSec: Option[Long],
      endTimeSec: Option[Long],
      onlyWithBodyFat: Boolean,
      modelOpt: Option[String],
      limit: Int
  ): IO[Vector[ScaleRecord]] =
    val clampedLimit = limit.max(1).min(200)
    val userFilter = cleanOpt(user)
    val startMsOpt = startTimeSec.map(s => if s > 100000000000L then s else s * 1000L)
    val endMsOpt = endTimeSec.map(s => if s > 100000000000L then s else s * 1000L)
    for
      st <- requireAuthenticatedState
      uidLong = st.userId.flatMap(_.toLongOption).getOrElse(0L)
      scaleModel <- resolveScaleModel(modelOpt)
      nowMs <- IO.realTimeInstant.map(_.toEpochMilli)
      initialCursor = endMsOpt.getOrElse(nowMs + 86400000L)
      acc <- fetchScalePages(
        uidLong = uidLong,
        model = scaleModel,
        cursorMs = initialCursor,
        startMsOpt = startMsOpt,
        userFilter = userFilter,
        onlyWithBodyFat = onlyWithBodyFat,
        limit = clampedLimit,
        pagesLeft = 15,
        collected = Vector.empty
      )
    yield acc

  private def fetchScalePages(
      uidLong: Long,
      model: String,
      cursorMs: Long,
      startMsOpt: Option[Long],
      userFilter: Option[String],
      onlyWithBodyFat: Boolean,
      limit: Int,
      pagesLeft: Int,
      collected: Vector[ScaleRecord]
  ): IO[Vector[ScaleRecord]] =
    if pagesLeft <= 0 || collected.size >= limit || cursorMs <= 0L || startMsOpt.exists(cursorMs < _) then
      IO.pure(collected.take(limit))
    else
      val inner = Json.obj(
        "param" -> Json.obj(
          "endTime" -> Json.fromLong(startMsOpt.getOrElse(1L).max(1L)),
          "beginTime" -> Json.fromLong(cursorMs)
        ),
        "model" -> Json.fromString(model),
        "uid" -> Json.fromLong(uidLong),
        "did" -> Json.fromInt(0)
      )
      callEcoScaleProxy("eco/scale/getData", Some(inner)).flatMap { res =>
        val rawItems = res.asArray.getOrElse(Vector.empty)
        if rawItems.isEmpty then IO.pure(collected.take(limit))
        else
          val parsedBatch = rawItems.flatMap(parseScaleItem)
          val filtered = parsedBatch.filter { r =>
            startMsOpt.forall(r.timestampMs >= _) &&
            userFilter.forall(u => r.userName.equalsIgnoreCase(u) || r.accountId == u) &&
            (!onlyWithBodyFat || r.bodyFatRate.exists(_ > 0.0))
          }
          val nextCollected = collected ++ filtered
          val lastCreateTime = rawItems.lastOption.flatMap(j => longOpt(j.hcursor, "createTime")).getOrElse(0L)
          if rawItems.size < 20 || nextCollected.size >= limit || lastCreateTime <= 1L || lastCreateTime >= cursorMs then
            IO.pure(nextCollected.take(limit))
          else
            fetchScalePages(uidLong, model, lastCreateTime - 1L, startMsOpt, userFilter, onlyWithBodyFat, limit, pagesLeft - 1, nextCollected)
      }

  def scaleLatest(user: Option[String], onlyWithBodyFat: Boolean): IO[Vector[ScaleRecord]] =
    for
      members <- scaleMembers
      userFilter = cleanOpt(user)
      targetMembers <- userFilter match
        case None => IO.pure(members)
        case Some(u) =>
          val matched = members.filter(m => m.name.equalsIgnoreCase(u) || m.accountId == u)
          if matched.nonEmpty then IO.pure(matched)
          else IO.raiseError(MijiaFailure("mijia_not_found", s"Scale member '$u' not found (available: ${members.map(_.name).mkString(", ")})"))
      recent <- scaleRecords(
        user = if targetMembers.size == 1 then Some(targetMembers.head.accountId) else None,
        startTimeSec = None,
        endTimeSec = None,
        onlyWithBodyFat = false,
        modelOpt = None,
        limit = 80
      )
    yield targetMembers.flatMap { m =>
      val forMember = recent.filter(r => r.accountId == m.accountId || r.userName == m.name)
      if onlyWithBodyFat then forMember.find(_.bodyFatRate.exists(_ > 0.0)).orElse(forMember.headOption)
      else forMember.headOption
    }

  // --- Wearable & Fitness Health ---

  def healthProfile: IO[HealthProfile] =
    callHealthChecked("user/get_miot_user_profile", None, method = "GET", domain = "healthapp").map { json =>
      val c = json.hcursor.downField("result")
      val goals = c.downField("regular_goal_list").focus.flatMap(_.asArray).getOrElse(Vector.empty)
      val activityGoal = goals
        .find(_.hcursor.get[Int]("field").toOption.contains(4))
        .flatMap(g => intOpt(g.hcursor, "target"))
      HealthProfile(
        userId = longOpt(c, "xiaomi_id").getOrElse(0L),
        name = cleanStrOpt(c, "name"),
        sex = cleanStrOpt(c, "sex"),
        birth = cleanStrOpt(c, "birth"),
        age = intOpt(c, "age"),
        heightCm = doubleOpt(c, "height").filter(_ > 0),
        weightKg = doubleOpt(c, "weight").filter(_ > 0),
        initialWeightKg = doubleOpt(c.downField("initial_weight"), "weight").filter(_ > 0),
        maxHeartRateBpm = intOpt(c.downField("record_max_hrm"), "hrm").filter(_ > 0),
        dailyStepGoal = intOpt(c, "daily_step_goal").filter(_ > 0),
        dailyCalorieGoalKcal = intOpt(c, "daily_cal_goal").filter(_ > 0),
        dailyActivityGoalMin = activityGoal.filter(_ > 0),
        dailySleepGoalMin = intOpt(c, "daily_sleep_goal").filter(_ > 0),
        region = cleanStrOpt(c, "region")
      )
    }

  def healthLatest(
      keysCsv: Option[String],
      sidFilter: Option[String],
      perKeyLimit: Int
  ): IO[Vector[HealthRecord]] =
    val keys = cleanOpt(keysCsv)
      .map(_.split(',').iterator.map(_.trim).filter(_.nonEmpty).toVector.distinct)
      .filter(_.nonEmpty)
      .getOrElse(DefaultHealthKeys)
    val lim = perKeyLimit.max(1).min(50)
    val sidOpt = cleanOpt(sidFilter)
    val paramsArr = Json.fromValues(keys.map(k => Json.obj("key" -> Json.fromString(k), "limit" -> Json.fromInt(if sidOpt.isDefined then (lim * 4).min(50) else lim))))
    callHealthChecked("data/get_latest_fitness_data", Some(Json.obj("params" -> paramsArr)), method = "GET").map { json =>
      val items = json.hcursor.downField("result").downField("data_list").focus.flatMap(_.asArray).getOrElse(Vector.empty)
      val parsed = items
        .map(parseHealthRecord)
        .filter(r => sidOpt.forall(_ == r.sid))
      keys.flatMap { k =>
        parsed.filter(_.key == k).sortBy(r => -r.timestampSec).take(lim)
      }
    }

  def healthSeries(
      key: String,
      startTimeSec: Option[Long],
      endTimeSec: Option[Long],
      days: Int,
      sidFilter: Option[String],
      limit: Int
  ): IO[Vector[HealthRecord]] =
    val cleanKey = key.trim
    if cleanKey.isEmpty then IO.raiseError(MijiaFailure("invalid_mijia", "Health metric 'key' must not be empty"))
    else
      val clampedLimit = limit.max(1).min(500)
      val clampedDays = days.max(1).min(365)
      val sidOpt = cleanOpt(sidFilter)
      for
        nowSec <- IO.realTimeInstant.map(_.getEpochSecond)
        effEnd = endTimeSec.map(normalizeEpochSec).getOrElse(nowSec)
        effStart = startTimeSec.map(normalizeEpochSec).getOrElse(effEnd - clampedDays.toLong * 86400L)
        _ <- if effStart > effEnd then IO.raiseError(MijiaFailure("invalid_mijia", "startTime must be <= endTime")) else IO.unit
        // Pad query start by 24h to bypass Xiaomi Health Cloud's 2-hour first-bucket drop bug
        paddedStart = (effStart - 86400L).max(1L)
        records <- fetchHealthSeriesPages(cleanKey, paddedStart, effEnd, effStart, sidOpt, clampedLimit, "", 10, Vector.empty)
      yield records

  private def fetchHealthSeriesPages(
      key: String,
      paddedStart: Long,
      effEnd: Long,
      effStart: Long,
      sidOpt: Option[String],
      limit: Int,
      nextKey: String,
      pagesLeft: Int,
      acc: Vector[HealthRecord]
  ): IO[Vector[HealthRecord]] =
    if pagesLeft <= 0 || acc.size >= limit then IO.pure(acc.take(limit))
    else
      val reqJson = Json.obj(
        "key" -> Json.fromString(key),
        "start_time" -> Json.fromLong(paddedStart),
        "end_time" -> Json.fromLong(effEnd),
        "reverse" -> Json.True,
        "next_key" -> Json.fromString(nextKey)
      )
      callHealthChecked("data/get_fitness_data_by_time", Some(reqJson), method = "GET").flatMap { json =>
        val rc = json.hcursor.downField("result")
        val items = rc.downField("data_list").focus.flatMap(_.asArray).getOrElse(Vector.empty)
        val parsed = items
          .map(parseHealthRecord)
          .filter(r => r.timestampSec >= effStart && r.timestampSec <= effEnd && sidOpt.forall(_ == r.sid))
        val merged = acc ++ parsed
        val hasMore = rc.get[Boolean]("has_more").getOrElse(false)
        val nk = rc.get[String]("next_key").getOrElse("")
        val oldestInBatch = items.flatMap(j => longOpt(j.hcursor, "time")).minOption.getOrElse(0L)
        if !hasMore || nk.isEmpty || nk == nextKey || merged.size >= limit || (items.nonEmpty && oldestInBatch < effStart) then
          IO.pure(merged.sortBy(r => -r.timestampSec).take(limit))
        else
          fetchHealthSeriesPages(key, paddedStart, effEnd, effStart, sidOpt, limit, nk, pagesLeft - 1, merged)
      }

  def healthDaily(
      key: String,
      tag: String,
      startTimeSec: Option[Long],
      endTimeSec: Option[Long],
      days: Int,
      limit: Int
  ): IO[Vector[HealthDailyItem]] =
    val cleanKey = key.trim
    val cleanTag = tag.trim
    if cleanKey.isEmpty || cleanTag.isEmpty then
      IO.raiseError(MijiaFailure("invalid_mijia", "key and tag must not be empty"))
    else
      val clampedLimit = limit.max(1).min(366)
      val clampedDays = days.max(1).min(366)
      for
        nowSec <- IO.realTimeInstant.map(_.getEpochSecond)
        effEnd = endTimeSec.map(normalizeEpochSec).getOrElse(nowSec + 86400L)
        effStart = startTimeSec.map(normalizeEpochSec).getOrElse(nowSec - clampedDays.toLong * 86400L)
        reqJson = Json.obj(
          "tag" -> Json.fromString(cleanTag),
          "key" -> Json.fromString(cleanKey),
          "start_time" -> Json.fromLong((effStart - 86400L).max(1L)),
          "end_time" -> Json.fromLong(effEnd),
          "reverse" -> Json.True,
          "limit" -> Json.fromInt(clampedLimit),
          "next_key" -> Json.fromString("")
        )
        res <- callHealthChecked("data/get_aggregated_fitness_data_by_time", Some(reqJson), method = "GET")
        items = res.hcursor.downField("result").downField("data_list").focus.flatMap(_.asArray).getOrElse(Vector.empty)
      yield items
        .map { j =>
          val c = j.hcursor
          val ts = longOpt(c, "time").getOrElse(0L)
          val dateStr = LocalDate.ofInstant(Instant.ofEpochSecond(ts), ZoneId.of("UTC")).toString
          val valJson = decodeEmbeddedJson(c.downField("value"))
          HealthDailyItem(
            date = dateStr,
            timestampSec = ts,
            tag = c.get[String]("tag").getOrElse(cleanTag),
            key = c.get[String]("key").getOrElse(cleanKey),
            sid = cleanStrOpt(c, "sid"),
            value = valJson
          )
        }
        .sortBy(d => -d.timestampSec)
        .take(clampedLimit)

  def healthWorkouts(
      category: Option[String],
      startTimeSec: Option[Long],
      endTimeSec: Option[Long],
      days: Int,
      limit: Int
  ): IO[Vector[WorkoutSummary]] =
    val clampedLimit = limit.max(1).min(100)
    val clampedDays = days.max(1).min(3650)
    for
      nowSec <- IO.realTimeInstant.map(_.getEpochSecond)
      effEnd = endTimeSec.map(normalizeEpochSec).getOrElse(nowSec)
      effStart = startTimeSec.map(normalizeEpochSec).getOrElse(effEnd - clampedDays.toLong * 86400L)
      fields = Vector(
        "start_time" -> Json.fromLong(effStart.max(1L)),
        "end_time" -> Json.fromLong(effEnd),
        "reverse" -> Json.True,
        "limit" -> Json.fromInt(clampedLimit),
        "next_key" -> Json.fromString("")
      ) ++ cleanOpt(category).map(cat => "category" -> Json.fromString(cat))
      res <- callHealthChecked("data/get_sport_records_by_time", Some(Json.obj(fields*)), method = "GET")
      items = res.hcursor.downField("result").downField("data_list").focus.flatMap(_.asArray).getOrElse(Vector.empty)
    yield items.map { j =>
      val c = j.hcursor
      val valJson = decodeEmbeddedJson(c.downField("value"))
      val vc = valJson.hcursor
      val startTs = longOpt(c, "time").orElse(longOpt(vc, "start_time")).getOrElse(0L)
      WorkoutSummary(
        id = cleanStrOpt(c, "id").orElse(cleanStrOpt(vc, "id")),
        sid = c.get[String]("sid").getOrElse(""),
        category = cleanStrOpt(c, "category").orElse(cleanStrOpt(vc, "category")).getOrElse("unknown"),
        startTime = Instant.ofEpochSecond(startTs).atZone(ShanghaiZone).toOffsetDateTime.toString,
        startEpochSec = startTs,
        endEpochSec = longOpt(vc, "end_time"),
        durationSec = intOpt(vc, "duration"),
        distanceMeters = doubleOpt(vc, "distance"),
        caloriesKcal = doubleOpt(vc, "calories"),
        avgHeartRateBpm = intOpt(vc, "avg_hrm").orElse(intOpt(vc, "avg_hr")),
        maxHeartRateBpm = intOpt(vc, "max_hrm").orElse(intOpt(vc, "max_hr")),
        steps = intOpt(vc, "steps"),
        value = valJson
      )
    }

object MijiaService:
  val DefaultScaleModel = "yunmai.scales.ms107"
  val DefaultHealthKeys: Vector[String] = Vector(
    "heart_rate",
    "single_heart_rate",
    "resting_heart_rate",
    "spo2",
    "stress",
    "sleep",
    "steps",
    "calories"
  )
  private val ShanghaiZone = ZoneId.of("Asia/Shanghai")

  def resource(home: Path, config: IO[MijiaConfig] = IO.pure(MijiaConfig())): Resource[IO, MijiaService] =
    val dir = home.resolve("mijia")
    val stateFile = dir.resolve("state.json")
    for
      client <- MijiaClient.resource(config)
      initialState <- Resource.eval(readDisk(stateFile))
      stateRef <- Resource.eval(Ref.of[IO, StoredMijiaState](initialState))
      specCacheRef <- Resource.eval(Ref.of[IO, Map[String, DeviceSpecResult]](Map.empty))
      mutex <- Resource.eval(Mutex[IO])
    yield new MijiaService(stateFile, stateRef, specCacheRef, mutex, client, config)

  private def readDisk(path: Path): IO[StoredMijiaState] = IO.blocking {
    if !Files.exists(path) then StoredMijiaState()
    else
      val raw = Files.readString(path, UTF_8)
      decode[StoredMijiaState](raw).getOrElse(StoredMijiaState())
  }

  private def writeDisk(path: Path, state: StoredMijiaState): IO[Unit] = IO.blocking {
    val parent = path.getParent
    if parent != null then Files.createDirectories(parent)
    val tmp = path.resolveSibling(path.getFileName.toString + ".tmp")
    Files.writeString(
      tmp,
      state.asJson.spaces2,
      UTF_8,
      StandardOpenOption.CREATE,
      StandardOpenOption.TRUNCATE_EXISTING,
      StandardOpenOption.WRITE
    )
    try Files.setPosixFilePermissions(tmp, PosixFilePermissions.fromString("rw-------"))
    catch case _: UnsupportedOperationException => ()
    Files.move(tmp, path, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE)
    ()
  }

  private def cleanOpt(opt: Option[String]): Option[String] =
    opt.map(_.trim).filter(_.nonEmpty)

  private def cleanStrOpt(c: io.circe.ACursor, field: String): Option[String] =
    c.downField(field).focus.flatMap(_.asString).map(_.trim).filter(_.nonEmpty)

  private def strOrLong(c: io.circe.ACursor, field: String): String =
    val f = c.downField(field)
    f.as[String].orElse(f.as[Long].map(_.toString)).orElse(f.as[Int].map(_.toString)).getOrElse("")

  private def intOpt(c: io.circe.ACursor, field: String): Option[Int] =
    val f = c.downField(field)
    f.as[Int].toOption.orElse(f.as[String].toOption.flatMap(_.trim.toIntOption))

  private def longOpt(c: io.circe.ACursor, field: String): Option[Long] =
    val f = c.downField(field)
    f.as[Long].toOption.orElse(f.as[String].toOption.flatMap(_.trim.toLongOption))

  private def doubleOpt(c: io.circe.ACursor, field: String): Option[Double] =
    val f = c.downField(field)
    f.as[Double].toOption.orElse(f.as[String].toOption.flatMap(_.trim.toDoubleOption))

  private def normalizeEpochSec(ts: Long): Long =
    if ts > 100000000000L then ts / 1000L else ts

  private def decodeEmbeddedJson(cursor: io.circe.ACursor): Json =
    cursor.focus match
      case Some(j) =>
        j.asString match
          case Some(s) => parseJson(s).getOrElse(j)
          case None    => j
      case None => Json.Null

  private def parseHealthRecord(j: Json): HealthRecord =
    val c = j.hcursor
    val ts = longOpt(c, "time").getOrElse(0L)
    val valJson = decodeEmbeddedJson(c.downField("value"))
    val zoneName = cleanStrOpt(c, "zone_name")
    val zone = zoneName.flatMap(z => scala.util.Try(ZoneId.of(z)).toOption).getOrElse(ShanghaiZone)
    HealthRecord(
      key = c.get[String]("key").getOrElse(""),
      sid = c.get[String]("sid").getOrElse(""),
      measuredAt = Instant.ofEpochSecond(ts).atZone(zone).toOffsetDateTime.toString,
      timestampSec = ts,
      updateTimeSec = longOpt(c, "update_time"),
      zoneOffsetSec = intOpt(c, "zone_offset"),
      zoneName = zoneName,
      value = valJson
    )

  private def parseDeviceSpec(raw: Json, urn: String, modelOpt: Option[String]): DeviceSpecResult =
    val c = raw.hcursor
    val services = c.downField("services").focus.flatMap(_.asArray).getOrElse(Vector.empty).map { sj =>
      val sc = sj.hcursor
      val siid = sc.get[Int]("iid").getOrElse(0)
      val props = sc.downField("properties").focus.flatMap(_.asArray).getOrElse(Vector.empty).map { pj =>
        val pc = pj.hcursor
        val vList = pc.downField("value-list").focus.flatMap(_.asArray).getOrElse(Vector.empty).map { vj =>
          val vc = vj.hcursor
          SpecValueItem(
            value = vc.downField("value").focus.getOrElse(Json.Null),
            description = vc.get[String]("description").getOrElse("")
          )
        }
        SpecPropertyInfo(
          siid = siid,
          piid = pc.get[Int]("iid").getOrElse(0),
          propType = pc.get[String]("type").getOrElse(""),
          description = pc.get[String]("description").getOrElse(""),
          format = pc.get[String]("format").getOrElse(""),
          access = pc.downField("access").focus.flatMap(_.asArray).getOrElse(Vector.empty).flatMap(_.asString),
          unit = cleanStrOpt(pc, "unit").filter(_ != "none"),
          valueRange = pc.downField("value-range").focus.flatMap(_.asArray),
          valueList = vList
        )
      }
      val actions = sc.downField("actions").focus.flatMap(_.asArray).getOrElse(Vector.empty).map { aj =>
        val ac = aj.hcursor
        SpecActionInfo(
          siid = siid,
          aiid = ac.get[Int]("iid").getOrElse(0),
          actionType = ac.get[String]("type").getOrElse(""),
          description = ac.get[String]("description").getOrElse(""),
          in = ac.downField("in").focus.flatMap(_.asArray).getOrElse(Vector.empty).flatMap(_.asNumber.flatMap(_.toInt)),
          out = ac.downField("out").focus.flatMap(_.asArray).getOrElse(Vector.empty).flatMap(_.asNumber.flatMap(_.toInt))
        )
      }
      val events = sc.downField("events").focus.flatMap(_.asArray).getOrElse(Vector.empty).map { ej =>
        val ec = ej.hcursor
        SpecEventInfo(
          siid = siid,
          eiid = ec.get[Int]("iid").getOrElse(0),
          eventType = ec.get[String]("type").getOrElse(""),
          description = ec.get[String]("description").getOrElse(""),
          arguments = ec.downField("arguments").focus.flatMap(_.asArray).getOrElse(Vector.empty).flatMap(_.asNumber.flatMap(_.toInt))
        )
      }
      SpecServiceInfo(
        siid = siid,
        serviceType = sc.get[String]("type").getOrElse(""),
        description = sc.get[String]("description").getOrElse(""),
        properties = props,
        actions = actions,
        events = events
      )
    }
    DeviceSpecResult(
      model = modelOpt,
      specType = c.get[String]("type").getOrElse(urn),
      description = c.get[String]("description").getOrElse(""),
      services = services
    )

  private def parseScaleItem(item: Json): Option[ScaleRecord] =
    val ic = item.hcursor
    val dataStr = ic.get[String]("data").getOrElse("")
    parseJson(dataStr).toOption.flatMap { dataJson =>
      val dc = dataJson.hcursor
      val uc = dc.downField("user")
      val fromSource = intOpt(ic, "fromSource").getOrElse(1)
      val createMs = longOpt(ic, "createTime")
        .orElse(longOpt(dc, "time").map(t => if t > 100000000000L then t else t * 1000L))
        .getOrElse(0L)
      val weightOpt = doubleOpt(dc, "weight")
      weightOpt.map { wKg =>
        val bodyResJsonOpt =
          if fromSource == 3 then cleanStrOpt(dc, "bodyResData").flatMap(s => parseJson(s).toOption)
          else None
        val bc = bodyResJsonOpt.map(_.hcursor).getOrElse(dc)

        val acctId = {
          val top = strOrLong(ic, "accountId")
          if top.nonEmpty && top != "0" then top else strOrLong(uc, "accountId")
        }
        val measuredIso = Instant.ofEpochMilli(createMs).atZone(ShanghaiZone).toOffsetDateTime.toString

        val guidance = ScaleControlGuidance(
          standardWeightKg = doubleOpt(bc, "swt").filter(_ > 0),
          weightControlKg = doubleOpt(bc, "wc"),
          fatControlKg = doubleOpt(bc, "fc"),
          muscleControlKg = doubleOpt(bc, "mc"),
          whr = doubleOpt(bc, "whr").filter(_ > 0),
          fatFreeBodyKg = doubleOpt(bc, "ffm").filter(_ > 0),
          moistureMassKg = doubleOpt(bc, "bwm").filter(_ > 0),
          proteinMassKg = doubleOpt(bc, "pm").filter(_ > 0),
          boneRate = doubleOpt(bc, "bmcp").filter(_ > 0)
        )
        val hasGuidance = guidance.productIterator.exists(_ != None)

        ScaleRecord(
          measuredAt = measuredIso,
          timestampMs = createMs,
          accountId = acctId,
          userName = uc.get[String]("name").getOrElse(""),
          did = cleanStrOpt(ic, "did").orElse(cleanStrOpt(uc, "deviceId")),
          model = cleanStrOpt(ic, "model"),
          weightKg = wKg,
          bmi = doubleOpt(bc, "bmi").orElse(doubleOpt(dc, "bmi")).filter(_ > 0),
          bodyFatRate = doubleOpt(bc, "bfp").filter(_ > 0),
          fatMassKg = doubleOpt(bc, "bfm").filter(_ > 0),
          muscleMassKg = doubleOpt(bc, "slm").filter(_ > 0),
          muscleRate = doubleOpt(bc, "slp").filter(_ > 0),
          skeletalMuscleMassKg = doubleOpt(bc, "smm").filter(_ > 0),
          moistureRate = doubleOpt(bc, "bwp").filter(_ > 0),
          proteinRate = doubleOpt(bc, "pp").filter(_ > 0),
          boneMassKg = doubleOpt(bc, "bmc").filter(_ > 0),
          visceralFat = doubleOpt(bc, "vfl").filter(_ > 0),
          basalMetabolismKcal = intOpt(bc, "bmr").filter(_ > 0),
          bodyAge = intOpt(bc, "ma").filter(_ > 0),
          bodyScore = intOpt(bc, "sbc").filter(_ > 0),
          heartRateBpm = intOpt(dc, "heartRate").filter(_ > 0),
          impedance50kHz = doubleOpt(dc, "bodyRes").filter(_ > 0),
          impedance250kHz = doubleOpt(dc, "bodyRes2").filter(_ > 0),
          guidance = if hasGuidance then Some(guidance) else None,
          reportFrom = cleanStrOpt(dc, "reportFrom")
        )
      }
    }
