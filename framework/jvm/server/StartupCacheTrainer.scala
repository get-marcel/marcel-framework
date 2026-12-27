package marcel.server

import marcel.boot.*
import marcel.effects.CommandPortRegistry
import marcel.policy.ReadPolicy
import marcel.runtime.store.S3EventLog

import cats.effect.{ExitCode, IO, IOApp}
import cats.effect.unsafe.IORuntime
import io.circe.Encoder

import java.net.URI
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.nio.file.Path
import java.time.Duration
import scala.concurrent.duration.DurationInt

/** Boots an app without entities through `AppRunner`, serves one request and exits, so a JVM run
  * with `-XX:AOTCacheOutput` records the classes every app loads. It holds no `app.*` class: the
  * JVM would serve a recorded one to every app that uses the cache.
  */
object StartupCacheTrainer extends IOApp:

  // $COVERAGE-OFF$
  // It runs in a JVM of its own, which records no coverage.
  override protected def runtime: IORuntime = MarcelRuntime.global

  def run(args: List[String]): IO[ExitCode] =
    for
      appEnv <- EnvParsing.loadOrCrash(AppEnv.parse(AppEnv.processEnv))
      _ <- AppRunner
        .serve(appEnv, IO(options(appEnv.dbPath)))
        .race(firstResponse(appEnv.port.value) *> loadS3Client)
        .timeout(1.minute)
    yield ExitCode.Success

  private def options(dbPath: Path): RuntimeOptions[Unit, Unit, Unit] =
    RuntimeOptions(
      dbPath = dbPath,
      entities = Nil,
      commandPorts = CommandPortRegistry.withoutPorts,
      ports = (),
      appPublicUrl = AppPublicUrl.forScenarios,
      readPolicy = ReadPolicy.denyAll,
      authContextEncoder = Encoder.encodeUnit
    )

  private def firstResponse(port: Int): IO[Unit] =
    val request =
      HttpRequest
        .newBuilder(URI.create(s"http://127.0.0.1:$port/__marcel/schema"))
        .timeout(Duration.ofSeconds(10))
        .build()
    IO.interruptible(
      HttpClient.newHttpClient().send(request, HttpResponse.BodyHandlers.discarding())
    ).map(_.statusCode)
      .flatMap(status => IO.raiseUnless(status == 200)(IllegalStateException(s"status $status")))
      .handleErrorWith(_ => IO.sleep(100.millis) *> firstResponse(port))

  // Port 9 refuses the call; the attempt alone loads the SDK's classes.
  private val loadS3Client: IO[Unit] =
    val unreachable = Map(
      S3EventLogEnv.EnvBucket -> "startup-cache",
      S3EventLogEnv.EnvEndpoint -> "http://127.0.0.1:9",
      S3EventLogEnv.EnvAccessKey -> "unused",
      S3EventLogEnv.EnvSecretKey -> "unused"
    )
    IO.fromOption(S3EventLogEnv.parse(unreachable))(IllegalStateException("no S3 settings"))
      .flatMap(
        S3EventLog.owned(_).use(_.canonicalEvents("startup-cache").compile.drain).attempt.void
      )
  // $COVERAGE-ON$
