package marcel.runtime

import marcel.runtime.store.*

import cats.effect.IO

import java.nio.file.{Files, Path}
import scala.concurrent.duration.*

/** Uses the wait for another process that still writes the app: a machine without a database file
  * builds one from the canonical log and keeps it at the end of the log. `prepareFile` leaves the
  * file at a path ready to follow the log from the returned anchor, and `replay` brings the tables
  * of a store to the end of its own log.
  */
private[marcel] final class StandbyDatabase(
    appName: Option[String],
    appId: String,
    dbPath: Path,
    s3log: S3EventLog,
    prepareFile: Path => IO[Option[LogAnchor]],
    replay: EventStore => IO[ReplayedLog]
):
  private val LookEvery = 250.millis
  private val LooksPerCatchUp = 8

  /** Returns once the app's lease is free, with the prepared file at `dbPath`. Returns at once when
    * the lease is free already, when `dbPath` exists, since the holder may write that very file, or
    * after a failure, which is logged.
    */
  def awaitFreeLease: IO[Unit] =
    IO.blocking(Files.exists(dbPath))
      .ifM(IO.unit, isLeaseHeld.ifM(prepareUntilFree, IO.unit))
      .handleErrorWith(error => line(s"standby: gave up, the boot starts over: $error"))

  private def prepareUntilFree: IO[Unit] =
    DatabaseFile.scratch(dbPath, "standby").use { file =>
      for
        _ <- line("standby: another process writes the app; preparing the database meanwhile")
        (took, anchor) <- prepareFile(file).timed
        _ <- EventStore.open(file).use { store =>
          val ready = catchUp(store, anchor.fold(0L)(_.seq)).timed.flatTap((followed, seq) =>
            line(s"standby: ready at seq $seq in ${(took + followed).toMillis}ms")
          )
          ready.flatMap((_, seq) => followUntilFree(store, seq))
        }
        _ <- IO
          .blocking(Files.exists(dbPath))
          .ifM(
            IO.unit,
            IO.blocking(DatabaseFile.checkpoint(file)) *> DatabaseFile.replace(dbPath, file)
          )
      yield ()
    }

  private def followUntilFree(store: EventStore, seq: Long): IO[Unit] =
    isHeldThrough(LooksPerCatchUp).ifM(
      s3log
        .lastSeq(appId)
        .flatMap(last => if last > seq then catchUp(store, seq) else IO.pure(seq))
        .flatMap(followUntilFree(store, _)),
      IO.unit
    )

  private def isHeldThrough(looks: Int): IO[Boolean] =
    if looks == 0 then IO.pure(true)
    else (IO.sleep(LookEvery) *> isLeaseHeld).ifM(isHeldThrough(looks - 1), IO.pure(false))

  private def catchUp(store: EventStore, seq: Long): IO[Long] =
    for
      _ <- store.replaceAfter(seq, s3log.canonicalEvents(appId, seq))
      replayed <- replay(store)
    yield replayed.eventCount

  private def isLeaseHeld: IO[Boolean] =
    IO.realTime.flatMap(now => s3log.isLeaseHeld(appId, now.toMillis))

  private def line(text: String): IO[Unit] = MarcelLog.line(appName, text)
