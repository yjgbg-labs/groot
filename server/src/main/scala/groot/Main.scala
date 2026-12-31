package groot

import cats.effect.{IO, IOApp, Resource}
import framework.rpcDsl.*
import framework.runtime.DynamicServer
import framework.validation.Contracts
import groot.core.config.{ApplicationConfig, ConfigLoader, ConfigRegistry, ConfigSection}
import groot.core.http.JdkHttp
import scala.concurrent.duration.*

object Main extends IOApp.Simple:
  val modules: Vector[GrootModule[?, ?]] = ModuleMacros.discover[GrootModule[?, ?]]
  val configSections: Vector[ConfigSection[?]] =
    ApplicationConfig.ServerSection +: modules.collect { case c: AnyConfigured => c.config }

  def run: IO[Unit] = (for
    home <- Resource.eval(IO(ApplicationConfig.defaultHome))
    configs <- ConfigLoader.sectionsResource(
      resolvePath = IO(ApplicationConfig.resolveConfigFile(home)),
      sections = configSections,
      pollInterval = 500.millis
    )
    given ConfigRegistry = configs
    serverSignal = configs.signal(ApplicationConfig.ServerSection)
    initServerCfg <- Resource.eval(serverSignal.get)
    dynamicOverlay <- Resource.eval(DynamicOverlayRegistry.create)
    http <- JdkHttp.clientResource()
    streams <- BlockingStreamPool.resource()
    registrars <- ModuleMacros.assemble((GrootHome(home), http, streams, dynamicOverlay))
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
