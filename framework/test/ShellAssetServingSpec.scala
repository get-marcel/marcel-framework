package marcel.test

import cats.effect.{IO, Resource}
import com.comcast.ip4s.{host, Port}
import fs2.io.file.{Files, Path as Fs2Path}
import marcel.boot.*
import marcel.policy.*
import marcel.runtime.*
import marcel.runtime.publication.{IndexRequirement, ShellAsset}
import marcel.server.*
import marcel.effects.CommandPortRegistry
import munit.CatsEffectSuite

import java.net.{ServerSocket, URI as JUri}
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.nio.file.Files as JFiles
import scala.concurrent.duration.*

class ShellAssetServingSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 60.seconds

  private val staticAssetWebDirectory =
    Resource.make(IO.blocking(JFiles.createTempDirectory("static-asset-startup-spec-")))(
      directory => Files[IO].deleteRecursively(Fs2Path.fromNioPath(directory))
    )

  private val freePort: IO[Int] =
    IO.blocking {
      val socket = new ServerSocket(0)
      try socket.getLocalPort
      finally socket.close()
    }

  private val runtimeOptions: IO[RuntimeOptions[Unit, Unit, Unit]] =
    IO(JFiles.createTempFile("shell-asset-serving-spec-", ".db")).map { dbPath =>
      RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        dbPath = dbPath,
        entities = Nil,
        ports = ()
      )
    }

  test("MarcelServer.run serves shell assets immutable only under a versioned URL"):
    val assets = ShellAsset.values.toList.map {
      case asset @ ShellAsset.AppJs => (asset, "console.log('app')", "application/javascript")
      case asset @ ShellAsset.BootJs => (asset, "console.log('boot')", "application/javascript")
      case asset @ ShellAsset.AppCss => (asset, "body { color: black; }", "text/css")
      case asset @ ShellAsset.ThemePresetsCss => (asset, ":root { --accent: blue; }", "text/css")
    }
    staticAssetWebDirectory.use { webDir =>
      for
        options <- runtimeOptions
        _ <- IO.blocking(
          assets.foreach { case (asset, body, _) =>
            JFiles.writeString(webDir.resolve(asset.fileName), body)
          }
        )
        portNumber <- freePort
        serverPort <- IO.fromOption(Port.fromInt(portNumber))(
          new RuntimeException(s"bad port $portNumber")
        )
        responses <- MarcelServer
          .run(
            options,
            Fs2Path.fromNioPath(webDir),
            host"127.0.0.1",
            serverPort,
            indexRequirement = IndexRequirement.PublishedOrSource,
            promotion = Promotion.BySupervisor,
            viewsJar = None
          )
          .use { _ =>
            IO.blocking {
              val client = HttpClient.newHttpClient()
              try
                for
                  (asset, _, _) <- assets
                  target <- List(s"${asset.servedPath}?v=0123abcd", asset.servedPath)
                yield
                  val request = HttpRequest
                    .newBuilder(JUri.create(s"http://127.0.0.1:$portNumber/$target"))
                    .GET()
                    .build()
                  target -> client.send(request, HttpResponse.BodyHandlers.ofString())
              finally client.close()
            }
          }
      yield assertEquals(
        responses.map((target, response) =>
          (
            target,
            response.statusCode(),
            response.body(),
            response.headers().firstValue("Content-Type").orElseThrow(),
            response.headers().firstValue("Cache-Control").orElseThrow()
          )
        ),
        assets.flatMap { case (asset, body, contentType) =>
          List(
            (
              s"${asset.servedPath}?v=0123abcd",
              200,
              body,
              contentType,
              "public, max-age=31536000, immutable"
            ),
            (asset.servedPath, 200, body, contentType, "no-cache")
          )
        }
      )
    }
