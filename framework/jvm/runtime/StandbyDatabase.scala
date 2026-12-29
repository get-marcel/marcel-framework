package marcel.runtime

import marcel.runtime.store.*

import cats.effect.{IO, Ref}
import cats.syntax.all.*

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
  private val MaxLooksBetweenTries = 128
  private val MaxCatchUpRounds = 5

  /** While another process holds the app's lease, prepares the file, and leaves it at `dbPath` once
    * the lease is free. Returns at once when the lease is free already, when `dbPath` exists, since
    * the holder may write that very file, or when the preparation fails, which is logged. A failure
    * to follow the log is tried again until the lease is free.
    */
  def prepareWhileLeaseHeld: IO[Unit] =
    IO.blocking(Files.exists(dbPath))
      .ifM(IO.unit, isLeaseHeld.ifM(prepareUntilFree, IO.unit))
      .handleErrorWith(error => line(s"standby: gave up, the boot starts over: $error"))

  /** Deletes what a process that was killed while it prepared left beside `dbPath`. Call it only
    * under the lease, since a process that waits on the same disk uses the same names.
    */
  def deleteLeftovers: IO[Unit] =
    List("standby", "standby.restore").traverse_(DatabaseFile.deleteScratch(dbPath, _))

  private def prepareUntilFree: IO[Unit] =
    DatabaseFile.scratch(dbPath, "standby").use { file =>
      for
        _ <- line("standby: another process writes the app; preparing the database meanwhile")
        startedAt <- IO.monotonic
        anchor <- prepareFile(file)
        preparedSeq <- Ref.of[IO, Long](anchor.fold(0L)(_.seq))
        _ <- EventStore.open(file).use { store =>
          val logReady = (IO.monotonic, preparedSeq.get).flatMapN((now, seq) =>
            line(s"standby: ready at seq $seq in ${(now - startedAt).toMillis}ms")
          )
          isDoneWhileHeld(catchUp(store, preparedSeq))
            .ifM(logReady *> followUntilFree(store, preparedSeq), IO.unit)
        }
        _ <- IO
          .blocking(Files.exists(dbPath))
          .ifM(IO.unit, DatabaseFile.replace(dbPath, file))
      yield ()
    }

  private def followUntilFree(store: EventStore, preparedSeq: Ref[IO, Long]): IO[Unit] =
    val catchUpIfBehind = (preparedSeq.get, s3log.lastSeq(appId)).flatMapN((seq, last) =>
      IO.whenA(last > seq)(catchUp(store, preparedSeq))
    )
    isHeldThrough(LooksPerCatchUp)
      .flatMap(if _ then isDoneWhileHeld(catchUpIfBehind) else IO.pure(false))
      .ifM(followUntilFree(store, preparedSeq), IO.unit)

  // Tries again after longer and longer waits. False once the lease is free.
  private def isDoneWhileHeld(work: IO[Unit], looks: Int = LooksPerCatchUp): IO[Boolean] =
    work.as(true).handleErrorWith { error =>
      line(s"standby: could not follow the log, trying again: $error") *>
        isHeldThrough(looks).ifM(
          isDoneWhileHeld(work, (looks * 2).min(MaxLooksBetweenTries)),
          IO.pure(false)
        )
    }

  // After a failed look, the lease counts as held.
  private def isHeldThrough(looks: Int): IO[Boolean] =
    (IO.sleep(LookEvery) *> isLeaseHeld).attempt.flatMap {
      case Right(false) => IO.pure(false)
      case _ if looks > 1 => isHeldThrough(looks - 1)
      case Right(true) => IO.pure(true)
      case Left(error) => line(s"standby: could not read the lease: $error").as(true)
    }

  // The log can grow during a round, so constant writes must not keep it here.
  private def catchUp(
      store: EventStore,
      preparedSeq: Ref[IO, Long],
      rounds: Int = MaxCatchUpRounds
  ): IO[Unit] =
    for
      seq <- preparedSeq.get
      _ <- store.replaceAfter(seq, s3log.canonicalEvents(appId, seq))
      replayed <- replay(store)
      _ <- preparedSeq.set(replayed.eventCount)
      last <- s3log.lastSeq(appId)
      _ <- IO.whenA(last > replayed.eventCount && rounds > 1)(
        catchUp(store, preparedSeq, rounds - 1)
      )
    yield ()

  private def isLeaseHeld: IO[Boolean] =
    IO.realTime.flatMap(now => s3log.isLeaseHeld(appId, now.toMillis))

  private def line(text: String): IO[Unit] = MarcelLog.line(appName, text)
