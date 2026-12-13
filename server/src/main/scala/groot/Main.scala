package groot

import cats.effect.{Deferred, IO, IOApp, Resource}
import cats.syntax.all.*
import framework.rpcDsl.*
import framework.runtime.DynamicServer
import framework.validation.Contracts
import groot.core.config.{ApplicationConfig, ConfigLoader, ConfigSection}
import groot.core.graaljs.{GraalCommandSdk, GraalJsConfig, GraalManager}
import groot.core.kv.{KvConfig, KvService}
import groot.core.shell.{ShellConfig, ShellService}
import scala.concurrent.duration.*

object Main extends IOApp.Simple:
  val modules: Vector[GrootModule] = ModuleMacros.discover[GrootModule]
  val configSections: Vector[ConfigSection[?]] =
    ApplicationConfig.ServerSection +: modules.flatMap(_.configSections)

  private def runBackgroundAll(tasks: Vector[IO[Unit]]): Resource[IO, Unit] =
    tasks.filterNot(_ eq IO.unit).traverse_(_.background)

  def run: IO[Unit] = (for
    home <- Resource.eval(IO(ApplicationConfig.defaultHome))
    configs <- ConfigLoader.sectionsResource(
      resolvePath = IO(ApplicationConfig.resolveConfigFile(home)),
      sections = configSections,
      pollInterval = 500.millis
    )
    _ <- Resource.eval(modules.traverse_(_.onConfigReady(configs)))
    serverSignal = configs.signal(ApplicationConfig.ServerSection)
    initServerCfg <- Resource.eval(serverSignal.get)
    commands <- Resource.eval(Deferred[IO, GraalCommandSdk])
    kv <- KvService.resource(home, config = configs.get(KvConfig.Section))
    shell <- ShellService.resource(home.resolve("shell"), config = configs.get(ShellConfig.Section), kv = Some(kv))
    graaljs <- GraalManager.resource(
      home.resolve("graaljs"),
      commands = commands.get,
      config = configs.signal(GraalJsConfig.Section)
    )
    ctx = ServerContext(home, configs, kv, shell, graaljs)
    mounted <- modules.traverse(_.mount(ctx))
  yield (initServerCfg, serverSignal, commands, mounted)).use { (initServerCfg, serverSignal, commands, mounted) =>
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

      mounted.foreach(_.register)

      command[PlainText]("health") {
        logSkip()
        handle { IO.pure(PlainText("ok")) }
      }
    }
    commands.complete(GraalCommandSdk(app, serverSignal.get.map(_.toSettings))) *>
      runBackgroundAll(mounted.map(_.background)).use(_ =>
        DynamicServer.serve(app, serverSignal.map(_.toSettings))
      )
  }
