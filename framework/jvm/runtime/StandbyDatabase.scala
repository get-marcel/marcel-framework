package marcel.runtime

import marcel.runtime.store.*

import cats.effect.{IO, Ref}
import cats.syntax.all.*

import scala.concurrent.duration.*

/** Uses the wait for another process that still writes the app: once no other process has the
  * locked database open, brings its file, or a new one, to the end of the canonical log and keeps
  * it there. `prepareFile` leaves that file ready to follow the log from the returned anchor, and
  * `replay` brings the tables of a store to the end of its own log.
  */
private[marcel] final class StandbyDatabase(
    appName: Option[String],
    appId: String,
    lock: DatabaseLock,
    s3log: S3EventLog,
    prepareFile: IO[Option[LogAnchor]],
    replay: EventStore => IO[ReplayedLog],
    leaseRequest: Option[LeaseRequest],
    cpuCredit: CpuCredit
):
  private val LookEvery = 250.millis
  // Each look costs CPU time, which a machine that saves some cannot spare.
  private val LookEveryWhileSaving = 2.seconds
  private val LooksPerCatchUp = 8
  private val MaxLooksBetweenTries = 128
  private val MaxCatchUpRounds = 5

  /** Needs `lock`. Returns, the file closed, once the lease may be taken. */
  def prepareWhileLeaseHeld: IO[Unit] =
    val prepare = isFileFreeWhileHeld.ifM(prepareUntilFree, IO.unit)
    val prepareOnce =
      prepare.handleErrorWith(error => line(s"standby: gave up, the boot starts over: $error"))
    orFalseIfUnread(isLeaseHeld)
      .ifM(leaseRequest.fold(prepareOnce)(_ => isDoneWhileHeld(prepare).void), IO.unit) *>
      orFalseIfUnread(leaseRequest.existsM(isTakenByPreviousMachine))
        .ifM(prepareWhileLeaseHeld, IO.unit)

  private def orFalseIfUnread(look: IO[Boolean]): IO[Boolean] =
    look.handleErrorWith(error => line(s"standby: could not read the lease: $error").as(false))

  private def isFileFreeWhileHeld: IO[Boolean] =
    val isOpen = DatabaseFile.isOpen(lock.path)
    def isClosedWhileHeld: IO[Boolean] =
      isHeldThrough(LooksPerCatchUp)
        .ifM(isOpen.ifM(isClosedWhileHeld, IO.pure(true)), IO.pure(false))
    val logWait =
      line("standby: another process of this machine has the database open; waiting for it")
    isOpen.ifM(logWait *> isClosedWhileHeld, IO.pure(true))

  private def prepareUntilFree: IO[Unit] =
    for
      _ <- line("standby: another process writes the app; preparing the database meanwhile")
      startedAt <- IO.monotonic
      mark <- cpuCredit.mark
      anchor <- prepareFile
      preparedSeq <- Ref.of[IO, Long](anchor.fold(0L)(_.seq))
      _ <- EventStore.open(lock.path).use { store =>
        val logReady = (IO.monotonic, preparedSeq.get).flatMapN((now, seq) =>
          line(s"standby: ready at seq $seq in ${(now - startedAt).toMillis}ms")
        )
        val follow = leaseRequest match
          case None => followUntilFree(store, preparedSeq, IO.pure(LookEvery))
          case Some(request) =>
            Ref.of[IO, FiniteDuration](LookEvery).flatMap { lookEvery =>
              val save =
                lookEvery.set(LookEveryWhileSaving) *> cpuCredit.save *> lookEvery.set(LookEvery)
              val saveThenAsk = cpuCredit.wasSpentSince(mark).ifM(save, IO.unit) *>
                askUntilCanceled(request)
              saveThenAsk.background.surround(followUntilFree(store, preparedSeq, lookEvery.get))
            }
        isDoneWhileHeld(catchUp(store, preparedSeq)).ifM(logReady *> follow, IO.unit)
      }
    yield ()

  private def askUntilCanceled(request: LeaseRequest): IO[Unit] =
    val ask = IO.realTime
      .flatMap(now => s3log.liveLease(appId, now.toMillis))
      .flatMap(_.traverse_(request.ask))
      .handleErrorWith(error => line(s"standby: could not read the lease: $error"))
    (ask *> IO.sleep(LeaseRequest.AskEvery)).foreverM

  private def followUntilFree(
      store: EventStore,
      preparedSeq: Ref[IO, Long],
      lookEvery: IO[FiniteDuration]
  ): IO[Unit] =
    val catchUpIfBehind = (preparedSeq.get, s3log.lastSeq(appId)).flatMapN((seq, last) =>
      IO.whenA(last > seq)(catchUp(store, preparedSeq))
    )
    isHeldThrough(LooksPerCatchUp, lookEvery)
      .flatMap(if _ then isDoneWhileHeld(catchUpIfBehind) else IO.pure(false))
      .ifM(followUntilFree(store, preparedSeq, lookEvery), IO.unit)

  // Tries again after longer and longer waits. False once the lease is free.
  private def isDoneWhileHeld(work: IO[Unit], looks: Int = LooksPerCatchUp): IO[Boolean] =
    work.as(true).handleErrorWith { error =>
      line(s"standby: could not prepare the database, trying again: $error") *>
        isHeldThrough(looks).ifM(
          isDoneWhileHeld(work, (looks * 2).min(MaxLooksBetweenTries)),
          IO.pure(false)
        )
    }

  // After a failed look, the lease counts as held.
  private def isHeldThrough(
      looks: Int,
      lookEvery: IO[FiniteDuration] = IO.pure(LookEvery)
  ): IO[Boolean] =
    (lookEvery.flatMap(IO.sleep(_)) *> isLeaseHeld).attempt.flatMap {
      case Right(false) => IO.pure(false)
      case _ if looks > 1 => isHeldThrough(looks - 1, lookEvery)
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
    IO.realTime.flatMap(now => s3log.liveLease(appId, now.toMillis)).map(_.isDefined)

  // The machine before this one goes first, or restarts could keep the app here.
  private def isTakenByPreviousMachine(request: LeaseRequest): IO[Boolean] =
    def isTakenWithin(looks: Long, free: LeaseBody): IO[Boolean] =
      (IO.sleep(LookEvery) *> (IO.realTime, s3log.lastLease(appId)).tupled).attempt.flatMap {
        case Right((now, Some(lease))) if lease != free => IO.pure(lease.isHeldAt(now.toMillis))
        case _ if looks > 1 => isTakenWithin(looks - 1, free)
        case _ => IO.pure(false)
      }
    val leave =
      line("standby: this machine had the app and stopped; the one before it may take it back")
    (IO.realTime, s3log.lastLease(appId)).flatMapN {
      case (now, Some(free)) if !free.isHeldAt(now.toMillis) =>
        val looks = (HandoffTiming.LeaveToPreviousFor / LookEvery).toLong
        request.isPreviousMachineUp(free).ifM(leave *> isTakenWithin(looks, free), IO.pure(false))
      case (_, lease) => IO.pure(lease.isDefined)
    }

  private def line(text: String): IO[Unit] = MarcelLog.line(appName, text)
