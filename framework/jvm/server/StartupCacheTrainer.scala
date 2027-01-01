package marcel.server

import marcel.boot.*
import marcel.runtime.Promotion
import marcel.runtime.store.S3EventLog

import cats.effect.{ExitCode, IO, IOApp}
import cats.effect.unsafe.IORuntime
import cats.syntax.all.*

import java.io.{OutputStream, PrintStream}
import scala.concurrent.duration.DurationInt

/** Boots [[StartupCacheApp]] through `AppRunner`, sends it requests for 20 seconds and exits, so a
  * JVM run with `-XX:AOTCacheOutput` records the classes every app loads and how the framework's
  * code runs under load, which lets a later start compile that code sooner. It holds no `app.*`
  * class: the JVM would serve a recorded one to every app that uses the cache.
  */
object StartupCacheTrainer extends IOApp:
  private val LoadDuration = 20.seconds
  private val Connections = 8

  // $COVERAGE-OFF$
  // It runs in a JVM of its own, which records no coverage.
  override protected def runtime: IORuntime = MarcelRuntime.global

  def run(args: List[String]): IO[ExitCode] =
    for
      appEnv <- EnvParsing.loadOrCrash(AppEnv.parse(AppEnv.processEnv))
      _ <- AppRunner
        // A command is refused until the app is promoted.
        .serve(appEnv.copy(promotion = Promotion.AtBoot), IO(StartupCacheApp.App.opts))
        .race(StartupCacheClient.open(appEnv.port.value).use(train) *> loadS3Client)
        .timeout(2.minutes)
    yield ExitCode.Success

  private def train(client: StartupCacheClient): IO[Unit] =
    firstResponse(client) *> withoutOutput(load(client))

  private def firstResponse(client: StartupCacheClient): IO[Unit] =
    client.schema.handleErrorWith(_ => IO.sleep(100.millis) *> firstResponse(client))

  private def load(client: StartupCacheClient): IO[Unit] =
    client
      .createOrders(Connections)
      .flatMap(_.parTraverse_(client.useOrder(_).foreverM).timeoutTo(LoadDuration, IO.unit))

  /** A build log has no use for the lines of each request. */
  private def withoutOutput(work: IO[Unit]): IO[Unit] =
    IO(System.out).bracket(_ =>
      IO(System.setOut(PrintStream(OutputStream.nullOutputStream()))) *> work
    )(terminal => IO(System.setOut(terminal)))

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
