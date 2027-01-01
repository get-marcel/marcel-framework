package marcel.server

import marcel.boot.*
import marcel.core.RefTo
import marcel.runtime.Promotion
import marcel.runtime.store.S3EventLog
import marcel.server.StartupCacheApp.TrainingOrder

import cats.effect.{ExitCode, IO, IOApp}
import cats.effect.unsafe.IORuntime
import cats.syntax.all.*
import fs2.Stream

import java.io.{OutputStream, PrintStream}
import scala.concurrent.duration.DurationInt

/** Boots [[StartupCacheApp]] through `AppRunner`, sends it requests and exits, so a JVM run with
  * `-XX:AOTCacheOutput` records the classes every app loads and how the framework's code runs. It
  * holds no `app.*` class: the JVM would serve a recorded one to every app that uses the cache.
  */
object StartupCacheTrainer extends IOApp:
  private val LoadDuration = 20.seconds
  private val ConcurrentOrders = 8

  // $COVERAGE-OFF$
  // It runs in a JVM of its own, which records no coverage.
  override protected def runtime: IORuntime = MarcelRuntime.global

  def run(args: List[String]): IO[ExitCode] =
    for
      appEnv <- EnvParsing.loadOrCrash(AppEnv.parse(AppEnv.processEnv))
      _ <- AppRunner
        // A command is refused until the app is promoted.
        .serve(
          appEnv.copy(promotion = Promotion.AtBoot),
          IO(StartupCacheApp.options(appEnv.dbPath))
        )
        .race(StartupCacheClient.open(appEnv.port.value).use(train) *> loadS3Client)
        .timeout(2.minutes)
    yield ExitCode.Success

  private def train(client: StartupCacheClient): IO[Unit] =
    for
      _ <- firstResponse(client)
      _ <- client.createOrders(ConcurrentOrders)
      orders <- client.listOrders.map(_.map(_.id))
      // Keep output on here: only the log names a failure's cause.
      _ <- orders.traverse_(client.useOrder(_, quantity = 2))
      _ <- withoutOutput(sendRequests(client, orders))
    yield ()

  private def firstResponse(client: StartupCacheClient): IO[Unit] =
    client.schema.handleErrorWith(_ => IO.sleep(100.millis) *> firstResponse(client))

  private def sendRequests(
      client: StartupCacheClient,
      orders: List[RefTo[TrainingOrder]]
  ): IO[Unit] =
    orders
      .parTraverse_(order =>
        Stream.iterate(3)(_ + 1).covary[IO].evalMap(client.useOrder(order, _)).compile.drain
      )
      .timeoutTo(LoadDuration, IO.unit)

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
