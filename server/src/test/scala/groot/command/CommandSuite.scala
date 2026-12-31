package groot.command

import cats.effect.{IO, Resource}
import cats.syntax.all.*
import framework.http.ServerSettings
import framework.model.JsonModel
import framework.rpcDsl.*
import framework.runtime.DynamicServer
import framework.validation.Validator
import fs2.concurrent.Signal
import groot.DynamicOverlayRegistry
import groot.bilibili.{BilibiliSearchItem, BilibiliSearchKind, BilibiliSearchOrder, BilibiliSearchResult, BilibiliSeasonEpisode, BilibiliVideo, BilibiliVideoPage}
import groot.core.config.ConfigLoader
import groot.core.graaljs.{GraalJsConfig, GraalManager, JavaScript}
import groot.core.kv.KvService
import groot.decide.{DecideChoiceRequest, DecideChoiceResult, DecideOptionScore}
import groot.mpv.{MpvInstanceStatus, MpvLoopMode, MpvPlayRequest, MpvValidation}
import groot.mgtv.{MgtvEpisode, MgtvResolvedStream, MgtvSearchItem, MgtvSearchResult, MgtvStreamResult, MgtvVideo, MgtvVideoQuality}
import groot.qishui.{QishuiArtist, QishuiAudioQuality, QishuiFeedMode, QishuiFeedResult, QishuiResolvedStream, QishuiSearchKind, QishuiSearchResult, QishuiStreamResult, QishuiTrackItem}
import io.circe.Json
import io.circe.parser.parse as parseJson
import java.nio.file.{Files, Path}
import java.util.concurrent.CopyOnWriteArrayList
import munit.CatsEffectSuite
import org.http4s.{Method, Request, Uri}
import org.typelevel.ci.CIString
import scala.jdk.CollectionConverters.*
import scala.util.Using

class CommandSuite extends CatsEffectSuite:
  private def tempDir: Resource[IO, Path] = Resource.make(
    IO.blocking(Files.createTempDirectory("groot-command-test-"))
  )(dir =>
    IO.blocking {
      if Files.exists(dir) then
        Using.resource(Files.walk(dir))(_.iterator().asScala.toVector.reverse.foreach(Files.deleteIfExists))
    }
  )

  test("CommandConfig and CommandAddRequest validate bounds, reserved names, and parameter schemas") {
    assert(Validator[CommandConfig].validate(CommandConfig()).isRight)
    assert(Validator[CommandConfig].validate(CommandConfig(maxCallDepth = 0)).isLeft)
    assert(Validator[CommandConfig].validate(CommandConfig(defaultTimeout = "bad")).isLeft)

    val hocon =
      """command {
        |  enabled = true
        |  seedBuiltins = false
        |  maxCommands = 64
        |  maxCallDepth = 3
        |  defaultCpu = "2s"
        |  defaultTimeout = "30s"
        |}
        |""".stripMargin
    val loaded = ConfigLoader.parseSection(hocon, CommandModule.config).fold(e => fail(e), identity)
    assertEquals(loaded.maxCommands, 64)
    assertEquals(loaded.seedBuiltins, false)

    val badReservedParam = CommandParamSpec(name = "cwd", description = "invalid reserved")
    assert(Validator[CommandParamSpec].validate(badReservedParam).isLeft)

    val badEnumType = CommandParamSpec(
      name = "mode",
      paramType = CommandParamType.integer,
      description = "enum on int is invalid",
      enumValues = Vector("a", "b")
    )
    assert(Validator[CommandParamSpec].validate(badEnumType).isLeft)
  }

  test("CommandModule seeds bilibili.play & qishui.play as pure GraalJS dynamic commands, updates /openapi.json ETag live, avoids nested maxConcurrent=1 deadlock, and blocks infinite recursion") {
    tempDir.use { dir =>
      val mpvCalls = new CopyOnWriteArrayList[MpvPlayRequest]()
      val swayTargets = new CopyOnWriteArrayList[String]()
      val decideCalls = new CopyOnWriteArrayList[DecideChoiceRequest]()

      // Restrict maxConcurrent=1 to prove nested GraalJS -> dynamic GraalJS command calls NEVER deadlock!
      val graalSig = Signal.constant[IO, GraalJsConfig](GraalJsConfig(maxConcurrent = 1))
      val cmdSig = Signal.constant[IO, CommandConfig](CommandConfig(maxCallDepth = 3))
      val settingsSig = Signal.constant[IO, ServerSettings](ServerSettings("127.0.0.1", 18080, 4L * 1024 * 1024))

      (for
        overlay <- Resource.eval(DynamicOverlayRegistry.create)
        kv <- KvService.resource(dir)
        graal <- GraalManager.resource(dir.resolve("graaljs"), overlay.sdk(settingsSig.get), graalSig)
        cmdSvc <- CommandService.resource(kv, graal, overlay, cmdSig)
      yield (overlay, graal, cmdSvc)).use { (overlay, graal, cmdSvc) =>
        // Mount minimal mock atomic primitives (bilibili, qishui, decide, mpv, sway) + CommandModule
        val baseApp = httpApp {
          openapi {
            endpoint("/openapi.json")
            info { title("GrootDynamicTest"); version("1.0.0") }
          }

          CommandModule.routes(cmdSvc)

          commands("mpv") {
            exposeOn(cli, codemode, graaljs)
            command[MpvInstanceStatus]("play") {
              val req = body[MpvPlayRequest]("play request")
              handle {
                IO {
                  val r = req.value
                  val _ = mpvCalls.add(r)
                  val firstPath = r.items.headOption.map(_.url)
                  MpvInstanceStatus(
                    name = r.name,
                    windowClass = Option.when(r.video)(MpvValidation.windowClassFor(r.name)),
                    video = r.video,
                    state = "playing",
                    pid = Some(1001L),
                    conId = Some(55L),
                    title = r.items.headOption.flatMap(_.title),
                    path = firstPath,
                    positionSec = r.startSec.getOrElse(0.0),
                    durationSec = 240.0,
                    paused = false,
                    volume = r.volume.map(_.toDouble).getOrElse(85.0),
                    muted = false,
                    speed = r.speed.getOrElse(1.0),
                    loop = r.loop.getOrElse(MpvLoopMode.none),
                    playlistPos = 0,
                    playlistCount = r.items.size,
                    startedAt = "2026-12-30T12:00:00Z"
                  )
                }
              }
            }
          }

          commands("sway") {
            exposeOn(cli, codemode, graaljs)
            command[Json]("present") {
              val target = param[String]("target", "target")
              val mode = param[Option[String]]("mode", "mode")
              val replaceStage = param[Option[Boolean]]("replaceStage", "replace")
              handle {
                IO {
                  val _ = (mode.value, replaceStage.value)
                  val _ = swayTargets.add(target.value)
                  Json.obj("presentedConIds" -> Json.arr(Json.fromLong(55L)))
                }
              }
            }
          }

          commands("decide") {
            exposeOn(cli, codemode, graaljs)
            command[DecideChoiceResult]("choice") {
              val req = body[DecideChoiceRequest]("choice req")
              handle {
                IO {
                  val r = req.value
                  val _ = decideCalls.add(r)
                  val mdl = r.model.getOrElse("Qwen3-4B-Q4_K_M")
                  if r.context.exists(_.contains("无匹配")) then
                    DecideChoiceResult(None, None, 0.9, 0.9, r.options.map(o => DecideOptionScore(o.id, 0.02)), mdl, 20L)
                  else
                    val idx = r.options.indexWhere(o => o.label.contains("[官方正版") || o.label.contains("[完整可播")) match
                      case i if i >= 0 => i
                      case _           => 0
                    val chosen = r.options(idx)
                    DecideChoiceResult(Some(chosen.id), Some(idx), 0.96, 0.01, r.options.map(o => DecideOptionScore(o.id, if o.id == chosen.id then 0.96 else 0.01)), mdl, 25L)
                }
              }
            }
          }

          commands("bilibili") {
            exposeOn(cli, codemode, graaljs)
            command[BilibiliSearchResult]("search") {
              val keyword = param[String]("keyword", "kw")
              val kind = param[BilibiliSearchKind]("kind", "kind") { default(BilibiliSearchKind.video) }
              val page = param[Int]("page", "page") { default(1) }
              val limit = param[Int]("limit", "limit") { default(15) }
              handle {
                IO.pure {
                  val _ = limit.value
                  val items =
                    if kind.value == BilibiliSearchKind.media then
                      Vector(
                        BilibiliSearchItem(
                          kind = "media",
                          seasonId = Some(373496L),
                          title = s"${keyword.value} 第一季",
                          subtitle = Some("电视剧"),
                          episodeCount = Some(6),
                          score = Some(9.4),
                          playUrl = "https://www.bilibili.com/bangumi/play/ss373496"
                        )
                      )
                    else Vector.empty
                  BilibiliSearchResult(keyword.value, kind.value, BilibiliSearchOrder.totalrank, page.value, items.size, true, items)
                }
              }
            }
            command[BilibiliVideo]("video") {
              val id = param[String]("id", "id")
              handle {
                IO.pure {
                  if id.value == "BV1akWw6REaC" then
                    BilibiliVideo(
                      kind = "video",
                      bvid = Some("BV1akWw6REaC"),
                      aid = Some(10002L),
                      cid = Some(20002L),
                      ugcSeasonId = Some(8801L),
                      ugcSeasonTitle = Some("编程语言合集"),
                      title = "Rust教程 第2集",
                      durationSec = 1800L,
                      playUrl = "https://www.bilibili.com/video/BV1akWw6REaC",
                      authenticated = true,
                      pages = Vector(
                        BilibiliVideoPage(1, 20002L, "第2集正片", 1800L, bvid = Some("BV1akWw6REaC"), playUrl = "https://www.bilibili.com/video/BV1akWw6REaC")
                      ),
                      seasonEpisodes = Vector(
                        BilibiliSeasonEpisode(1, bvid = Some("BV1W8WJ6oEjp"), cid = 20001L, title = "第1集", durationSec = 3400L, pageCount = 1, current = false, playUrl = "https://www.bilibili.com/video/BV1W8WJ6oEjp"),
                        BilibiliSeasonEpisode(2, bvid = Some("BV1akWw6REaC"), cid = 20002L, title = "第2集", durationSec = 1800L, pageCount = 1, current = true, playUrl = "https://www.bilibili.com/video/BV1akWw6REaC"),
                        BilibiliSeasonEpisode(3, bvid = Some("BV1zzZZ6oEaa"), cid = 20003L, title = "第3集", durationSec = 2400L, pageCount = 2, current = false, playUrl = "https://www.bilibili.com/video/BV1zzZZ6oEaa")
                      )
                    )
                  else
                    BilibiliVideo(
                      kind = "pgc",
                      seasonId = Some(373496L),
                      epId = Some(8890066L),
                      title = "洛基 第一季",
                      durationSec = 3000L,
                      playUrl = "https://www.bilibili.com/bangumi/play/ss373496",
                      authenticated = true,
                      progressSec = Some(125L),
                      lastPlayPage = Some(1),
                      pages = Vector(
                        BilibiliVideoPage(1, 101L, "第1集 荣耀使命", 3000L, epId = Some(8890066L), playUrl = "https://www.bilibili.com/bangumi/play/ep8890066"),
                        BilibiliVideoPage(2, 102L, "第2集 时间变体", 3100L, epId = Some(8890067L), playUrl = "https://www.bilibili.com/bangumi/play/ep8890067")
                      )
                    )
                }
              }
            }
          }

          commands("qishui") {
            exposeOn(cli, codemode, graaljs)
            command[QishuiSearchResult]("search") {
              val keyword = param[String]("keyword", "kw")
              val kind = param[QishuiSearchKind]("kind", "kind") { default(QishuiSearchKind.track) }
              val limit = param[Int]("limit", "limit") { default(15) }
              val offset = param[Int]("offset", "offset") { default(0) }
              handle {
                IO.pure {
                  val _ = limit.value
                  QishuiSearchResult(
                    keyword = keyword.value,
                    kind = kind.value,
                    offset = offset.value,
                    nextOffset = 1,
                    hasMore = false,
                    tracks = Vector(
                      QishuiTrackItem(
                        id = "6726058371088123905",
                        name = "我还想她",
                        artists = Vector(QishuiArtist("301", "林俊杰")),
                        album = Some("西界"),
                        durationSec = 247.51,
                        vipRequired = true,
                        playable = "full",
                        qualities = Vector("high", "lossless"),
                        collectedCount = Some(210000L),
                        commentCount = Some(8500L)
                      )
                    )
                  )
                }
              }
            }
            command[Vector[QishuiFeedMode]]("modes") {
              handle {
                IO.pure(Vector(QishuiFeedMode(34, "专注模式", Some("场景"))))
              }
            }
            command[QishuiFeedResult]("feed") {
              val sceneId = param[Option[Int]]("sceneId", "scene")
              val limit = param[Int]("limit", "limit") { default(15) }
              val reset = param[Boolean]("reset", "reset") { default(false) }
              handle {
                IO.pure {
                  val _ = (limit.value, reset.value)
                  QishuiFeedResult(
                    sceneId = sceneId.value,
                    hasMore = true,
                    tracks = Vector(
                      QishuiTrackItem("6726058371088123905", "我还想她", Vector(QishuiArtist("301", "林俊杰")), durationSec = 247.51)
                    )
                  )
                }
              }
            }
            command[QishuiStreamResult]("stream") {
              val ids = param[List[String]]("ids", "ids")
              val quality = param[Option[QishuiAudioQuality]]("quality", "quality")
              handle {
                IO.pure {
                  val q = quality.value.getOrElse(QishuiAudioQuality.lossless).toString
                  val streams = ids.value.toVector.map { tid =>
                    QishuiResolvedStream(
                      id = tid,
                      name = "我还想她",
                      artists = Vector(QishuiArtist("301", "林俊杰")),
                      durationSec = 247.51,
                      url = s"https://v26.douyinvod.com/$tid.mp4",
                      decryptionKey = Some("0123456789abcdef0123456789abcdef"),
                      quality = q,
                      bitrateKbps = 1003,
                      codec = "flac",
                      encrypted = true,
                      previewOnly = false
                    )
                  }
                  QishuiStreamResult(ids.value.size, streams.size, streams)
                }
              }
            }
          }

          commands("mgtv") {
            exposeOn(cli, codemode, graaljs)
            command[MgtvSearchResult]("search") {
              val keyword = param[String]("keyword", "kw")
              val page = param[Int]("page", "page") { default(1) }
              val limit = param[Int]("limit", "limit") { default(15) }
              handle {
                IO.pure {
                  val _ = limit.value
                  MgtvSearchResult(
                    keyword = keyword.value,
                    page = page.value,
                    totalHits = 1,
                    items = Vector(
                      MgtvSearchItem(
                        kind = "program",
                        cid = Some("796526"),
                        vid = Some("24015754"),
                        title = "再见爱人 第五季",
                        year = Some("2025"),
                        category = Some("综艺"),
                        updateInfo = Some("全13期"),
                        vipBadge = Some("VIP"),
                        playUrl = "https://www.mgtv.com/h/796526.html"
                      )
                    )
                  )
                }
              }
            }
            command[MgtvVideo]("video") {
              val id = param[String]("id", "id")
              val includeExtras = param[Boolean]("includeExtras", "extras") { default(false) }
              handle {
                IO.pure {
                  val _ = (id.value, includeExtras.value)
                  MgtvVideo(
                    cid = Some("796526"),
                    vid = "23632399",
                    title = "再见爱人 第五季",
                    videoTitle = "再见爱人第五季 第1期上",
                    category = Some("综艺"),
                    durationSec = 4108L,
                    playUrl = "https://www.mgtv.com/b/796526/23632399.html",
                    authenticated = true,
                    progressSec = Some(480L),
                    lastPlayVid = Some("23632403"),
                    lastPlayIndex = Some(2),
                    episodes = Vector(
                      MgtvEpisode(1, "23632399", Some("796526"), Some("1"), "再见爱人第五季 第1期上", None, 4108L, false, true, None, "https://www.mgtv.com/b/796526/23632399.html"),
                      MgtvEpisode(2, "23632403", Some("796526"), Some("2"), "再见爱人第五季 第1期中", None, 4357L, true, true, None, "https://www.mgtv.com/b/796526/23632403.html"),
                      MgtvEpisode(3, "23608942", Some("796526"), Some("3"), "再见爱人第五季 第1期下", None, 4115L, true, true, None, "https://www.mgtv.com/b/796526/23608942.html")
                    )
                  )
                }
              }
            }
            command[MgtvStreamResult]("stream") {
              val ids = param[List[String]]("ids", "ids")
              val quality = param[Option[MgtvVideoQuality]]("quality", "quality")
              handle {
                IO.pure {
                  val q = quality.value.getOrElse(MgtvVideoQuality.fhd)
                  val streams = ids.value.toVector.map { v =>
                    MgtvResolvedStream(
                      vid = v,
                      cid = Some("796526"),
                      title = s"再见爱人第五季 ($v)",
                      durationSec = 4357L,
                      url = s"https://pcvideoaliyun.titan.mgtv.com/$v.m3u8",
                      quality = q,
                      qualityLabel = "1080P SDR",
                      bitrateKbps = 1650,
                      codec = "H264",
                      vipRequired = true
                    )
                  }
                  MgtvStreamResult(ids.value.size, streams.size, "https://www.mgtv.com/", streams)
                }
              }
            }
          }
        }

        val appSignal = overlay.bind(baseApp)
        val http = DynamicServer.httpApp(appSignal, settingsSig)

        def fetchOpenApi: IO[(String, Option[String])] =
          http.run(Request[IO](Method.GET, Uri.unsafeFromString("/openapi.json"))).flatMap { resp =>
            resp.bodyText.compile.string.map { txt =>
              (txt, resp.headers.get(CIString("ETag")).map(_.head.value))
            }
          }

        def callHttp(uri: String): IO[(Int, Json)] =
          http.run(Request[IO](Method.GET, Uri.unsafeFromString(uri))).flatMap { resp =>
            resp.bodyText.compile.string.map { txt =>
              (resp.status.code, parseJson(txt).getOrElse(Json.fromString(txt)))
            }
          }

        for
          // 1. Built-in commands are seeded and valid OpenAPI 3.1 paths exist immediately
          listed0 <- cmdSvc.list()
          _ = assertEquals(listed0.map(_.id), Vector("bilibili.play", "mgtv.play", "qishui.play"))
          _ = assert(listed0.forall(_.builtin))
          (spec0, etag0) <- fetchOpenApi
          parsed0 = new io.swagger.v3.parser.OpenAPIV3Parser().readContents(spec0, null, null)
          _ = assert(parsed0.getOpenAPI != null, s"OpenAPI parse errors: ${parsed0.getMessages}")
          _ = assert(parsed0.getOpenAPI.getPaths.containsKey("/bilibili/play"))
          _ = assert(parsed0.getOpenAPI.getPaths.containsKey("/mgtv/play"))
          _ = assert(parsed0.getOpenAPI.getPaths.containsKey("/qishui/play"))

          // 2. Built-in bilibili.play over HTTP: query -> stripQualifiers("美剧 洛基") -> decide -> video -> mpv + sway (NO presentedConIds!)
          (bSt, bJson) <- callHttp("/bilibili/play?query=%E7%BE%8E%E5%89%A7+%E6%B4%9B%E5%9F%BA")
          _ = assertEquals(bSt, 200, bJson.noSpaces)
          _ = assertEquals(bJson.hcursor.get[String]("kind"), Right("pgc"))
          _ = assertEquals(bJson.hcursor.get[Double]("startSec"), Right(125.0))
          _ = assertEquals(bJson.hcursor.get[Int]("queuedCount"), Right(2))
          _ = assertEquals(bJson.hcursor.get[Boolean]("presented"), Right(true))
          _ = assert(bJson.hcursor.downField("presentedConIds").focus.isEmpty, "bilibili.play must not leak presentedConIds")
          _ = assertEquals(swayTargets.get(0), "groot-mpv-main")

          // 2b. Built-in bilibili.play UP-owner ugc_season anthology queueing
          (bAnthSt, bAnthJson) <- callHttp("/bilibili/play?id=BV1akWw6REaC&present=false")
          _ = assertEquals(bAnthSt, 200, bAnthJson.noSpaces)
          _ = assertEquals(bAnthJson.hcursor.get[Int]("queuedCount"), Right(3))
          _ = assertEquals(
            mpvCalls.get(1).items.map(_.url),
            Vector(
              "https://www.bilibili.com/video/BV1akWw6REaC?p=1",
              "https://www.bilibili.com/video/BV1zzZZ6oEaa?p=1",
              "https://www.bilibili.com/video/BV1zzZZ6oEaa?p=2"
            )
          )

          // 2c. Tagged validation & 404 errors map cleanly to HTTP status + ErrorBody
          (bBadSt, bBadJson) <- callHttp("/bilibili/play?id=BV1akWw6REaC&mpvName=cast")
          _ = assertEquals(bBadSt, 400)
          _ = assertEquals(bBadJson.hcursor.get[String]("code"), Right("invalid_bilibili"))
          (bNoneSt, _) <- callHttp("/bilibili/play?query=%E6%97%A0%E5%8C%B9%E9%85%8D")
          _ = assertEquals(bNoneSt, 404)

          // 3. Built-in qishui.play over nested GraalJS (with maxConcurrent = 1!) proves zero deadlock!
          outerTask <- graal.submit(
            JavaScript.source("""return (await tools.qishui.play({ query: "我还想她 林俊杰" })).body;"""),
            cpu = "5s",
            timeout = "30s"
          )
          outerRes <- graal.result(outerTask.id, wait = true)
          _ = assertEquals(outerRes.state, "succeeded", outerRes.error.toString)
          qJson = outerRes.result.get
          _ = assertEquals(qJson.hcursor.get[String]("mpvName"), Right("music"))
          _ = assertEquals(qJson.hcursor.downField("nowPlaying").get[String]("quality"), Right("lossless"))
          _ = assertEquals(qJson.hcursor.downField("nowPlaying").get[Boolean]("previewOnly"), Right(false))
          qMpvReq = mpvCalls.get(2)
          _ = assertEquals(qMpvReq.items.size, 1)
          _ = assertEquals(qMpvReq.items.head.title, Some("我还想她 - 林俊杰"))
          _ = assertEquals(qMpvReq.items.head.decryptionKey, Some("0123456789abcdef0123456789abcdef"))

          // 3b. Built-in mgtv.play: query -> decide (cid:796526) -> video (resume ep 2 at 480s) -> stream -> mpv (ytdl=false + Referer) -> sway
          (mSt, mJson) <- callHttp("/mgtv/play?query=%E5%86%8D%E8%A7%81%E7%88%B1%E4%BA%BA")
          _ = assertEquals(mSt, 200, mJson.noSpaces)
          _ = assertEquals(mJson.hcursor.get[Int]("selectedEpisode"), Right(2))
          _ = assertEquals(mJson.hcursor.get[Double]("startSec"), Right(480.0))
          _ = assertEquals(mJson.hcursor.get[Int]("queuedCount"), Right(2))
          _ = assertEquals(mJson.hcursor.get[Boolean]("presented"), Right(true))
          mMpvReq = mpvCalls.get(3)
          _ = assertEquals(mMpvReq.items.map(_.url), Vector("https://pcvideoaliyun.titan.mgtv.com/23632403.m3u8", "https://pcvideoaliyun.titan.mgtv.com/23608942.m3u8"))
          _ = assertEquals(mMpvReq.items.head.ytdl, false)
          _ = assertEquals(mMpvReq.headers.get("Referer"), Some("https://www.mgtv.com/"))

          // 4. Reject shadowing compiled static commands or reserved namespaces with 409 command_conflict
          conflictStatic <- cmdSvc.add(
            "mpv.play",
            enabled = true,
            CommandAddRequest(description = "shadow", code = "return 1;")
          ).attempt
          _ = assert(conflictStatic.left.exists { case e: CommandFailure => e.code == "command_conflict"; case _ => false })

          conflictReserved <- cmdSvc.add(
            "command.hack",
            enabled = true,
            CommandAddRequest(description = "reserved", code = "return 1;")
          ).attempt
          _ = assert(conflictReserved.left.exists { case e: CommandFailure => e.code == "command_conflict"; case _ => false })

          // 5. Hot-add custom command tv.greet -> ETag changes, immediately callable over HTTP and nested GraalJS!
          added <- cmdSvc.add(
            "tv.greet",
            enabled = true,
            CommandAddRequest(
              description = "Custom living-room greeting command",
              groupDescription = Some("Living-room TV workflows"),
              params = Vector(
                CommandParamSpec("who", CommandParamType.string, "Target name", default = Some(Json.fromString("HTPC"))),
                CommandParamSpec("times", CommandParamType.integer, "Repeat count", default = Some(Json.fromInt(2)), minimum = Some(1), maximum = Some(5))
              ),
              code = """return { greeting: Array(Number(args.times)).fill("Hi " + args.who).join("! ") };"""
            )
          )
          _ = assertEquals(added.builtin, false)
          (_, etag1) <- fetchOpenApi
          _ = assertNotEquals(etag1, etag0, "Expected /openapi.json ETag to update immediately on command.add")
          (gSt, gJson) <- callHttp("/tv/greet?who=Groot&times=3")
          _ = assertEquals(gSt, 200)
          _ = assertEquals(gJson.hcursor.get[String]("greeting"), Right("Hi Groot! Hi Groot! Hi Groot"))

          // 6. Infinite self-recursion is blocked cleanly by maxCallDepth
          _ <- cmdSvc.add(
            "tv.loop",
            enabled = true,
            CommandAddRequest(
              description = "Self-recursive command",
              code = """return (await tools.tv.loop({})).body;"""
            )
          )
          (loopSt, loopJson) <- callHttp("/tv/loop")
          _ = assertEquals(loopSt, 400, loopJson.noSpaces)
          _ = assert(
            loopJson.noSpaces.contains("command_recursion_limit"),
            s"Expected command_recursion_limit in ${loopJson.noSpaces}"
          )

          // 7. Remove & reset built-in commands (verifies orthogonal feed='default', numeric sceneId, and scene name)
          _ <- cmdSvc.remove("qishui.play")
          (afterRmSt, _) <- callHttp("/qishui/play?feed=default")
          _ = assertEquals(afterRmSt, 404)
          _ <- cmdSvc.reset(Some("qishui.play"))
          (afterResetSt, _) <- callHttp("/qishui/play?feed=34")
          _ = assertEquals(afterResetSt, 200)
          (namedFeedSt, namedFeedJson) <- callHttp("/qishui/play?feed=%E4%B8%93%E6%B3%A8%E6%A8%A1%E5%BC%8F")
          _ = assertEquals(namedFeedSt, 200, namedFeedJson.noSpaces)
          _ = assertEquals(namedFeedJson.hcursor.get[String]("source"), Right("feed:34:专注模式"))
        yield ()
      }
    }
  }
