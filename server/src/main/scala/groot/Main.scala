package groot

import cats.effect.{Deferred, IO, IOApp, Resource}
import cats.syntax.all.*
import framework.rpcDsl.*
import framework.runtime.DynamicServer
import framework.validation.Contracts
import groot.core.config.{ApplicationConfig, ConfigLoader, ConfigSection}
import groot.core.graaljs.{GraalCommandSdk, GraalJsConfig, GraalManager}
import groot.core.http.JdkHttp
import groot.core.kv.{KvConfig, KvService}
import groot.core.shell.{ShellConfig, ShellService}
import scala.concurrent.duration.*

object Main extends IOApp.Simple:
  val modules: Vector[GrootModule[?, ?]] = ModuleMacros.discover[GrootModule[?, ?]]
  val configSections: Vector[ConfigSection[?]] =
    ApplicationConfig.ServerSection +: modules.flatMap(_.configSection)

  def run: IO[Unit] = (for
    home <- Resource.eval(IO(ApplicationConfig.defaultHome))
    configs <- ConfigLoader.sectionsResource(
      resolvePath = IO(ApplicationConfig.resolveConfigFile(home)),
      sections = configSections,
      pollInterval = 500.millis
    )
    serverSignal = configs.signal(ApplicationConfig.ServerSection)
    initServerCfg <- Resource.eval(serverSignal.get)
    dynamicOverlay <- Resource.eval(DynamicOverlayRegistry.create)
    http <- JdkHttp.clientResource()
    kv <- KvService.resource(home, config = configs.get(KvConfig.Section))
    shell <- ShellService.resource(home.resolve("shell"), config = configs.get(ShellConfig.Section), kv = Some(kv))
    graaljs <- GraalManager.resource(
      home.resolve("graaljs"),
      commands = dynamicOverlay.sdk(serverSignal.get.map(_.toSettings)),
      config = configs.signal(GraalJsConfig.Section)
    )
    streams <- BlockingStreamPool.resource()
    ctx = ServerContext(home, configs, http, kv, shell, graaljs, streams, dynamicOverlay)
    registrars <- modules.traverse(_.mount(ctx))
  yield (initServerCfg, serverSignal, dynamicOverlay, registrars)).use { (initServerCfg, serverSignal, dynamicOverlay, registrars) =>
    val app = httpApp {
      server {
        host(initServerCfg.host.trim)
        port(initServerCfg.port)
        maxBodyBytes(initServerCfg.maxBodyBytes)
        if initServerCfg.accessLog then accessLog()
        cors {
          val origins = initServerCfg.cors.allowOrigins.split(",").map(_.trim).filter(_.nonEmpty).toVector
          allowOrigins(origins.headOption.getOrElse("*"), origins.drop(1)*)
          allowMethods("GET", "HEAD", "POST", "PUT", "PATCH", "DELETE", "OPTIONS")
          allowHeaders("*")
          exposeHeaders("ETag", "Allow")
          allowCredentials(false)
          maxAge(Contracts.parseDuration(initServerCfg.cors.maxAge))
        }
      }

      openapi {
        endpoint("/openapi.json")
        info {
          title("Groot")
          version("1.0.0")
        }
      }

      registrars.foreach(_(using summon))

      command[PlainText]("health") {
        logSkip()
        handle { IO.pure(PlainText("ok")) }
      }
    }
    val appSignal = dynamicOverlay.bind(app)
    DynamicServer.serve(appSignal, serverSignal.map(_.toSettings))
  }
