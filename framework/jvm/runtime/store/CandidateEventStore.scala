package marcel.runtime.store

import marcel.runtime.*
import marcel.runtime.db.{EntityTableRepo, EntityTables, TableReads}

import marcel.core.*
import marcel.policy.RowKey
import marcel.read.CommittedState

import cats.effect.std.Semaphore
import cats.effect.{IO, Ref, Resource}
import fs2.Stream
import org.sqlite.{SQLiteConfig, SQLiteOpenMode}

import java.nio.channels.FileChannel
import java.nio.file.{Files, Path, StandardCopyOption, StandardOpenOption}

// Nothing else may write the canonical file while a candidate waits.
private[marcel] final class CandidateEventStore private (
    val store: EventStore,
    val replaceCanonical: IO[Either[PromotionFailure, Unit]]
)

private[marcel] object CandidateEventStore:

  private final case class OpenStore(store: EventStore, close: IO[Unit])

  private enum Stage:
    case Candidate(open: OpenStore)
    case CandidateClosed, Moved

    /** The file has moved, but a crash may still undo it. */
    case Unsynced(open: OpenStore)
    case Canonical(open: OpenStore)

  def open(canonical: Path): Resource[IO, CandidateEventStore] =
    val candidate = canonical.resolveSibling(s"${canonical.getFileName}.candidate")
    def openAt(path: Path): IO[OpenStore] =
      EventStore.open(path).allocated.map(OpenStore(_, _))
    for
      _ <- Resource.eval(IO.blocking(copyFile(canonical, candidate)))
      stage <- Resource.make(
        openAt(candidate).flatMap(opened => Ref[IO].of[Stage](Stage.Candidate(opened)))
      )(_.get.flatMap {
        case Stage.Candidate(opened) => opened.close
        case Stage.Unsynced(opened) => opened.close
        case Stage.Canonical(opened) => opened.close
        case Stage.CandidateClosed | Stage.Moved => IO.unit
      })
      swapLock <- Resource.eval(Semaphore[IO](ConcurrentReaders))
      openedReads = currentStore(stage).map(_.tableReads)
      tableReads = TableReads.SwitchableReads()
      _ <- Resource.eval(tableReads.during(IO.unit)(openedReads))
    yield
      def advance(current: Stage): IO[Unit] = current match
        case Stage.Candidate(opened) =>
          opened.close.guarantee(stage.set(Stage.CandidateClosed)) *>
            advance(Stage.CandidateClosed)
        case Stage.CandidateClosed =>
          IO.blocking(moveOver(candidate, canonical)) *> stage.set(Stage.Moved) *>
            advance(Stage.Moved)
        case Stage.Moved =>
          openAt(canonical).flatMap { opened =>
            stage.set(Stage.Unsynced(opened)) *> advance(Stage.Unsynced(opened))
          }
        case Stage.Unsynced(opened) =>
          IO.blocking(syncDirectoryOf(canonical)) *> stage.set(Stage.Canonical(opened))
        case Stage.Canonical(_) => IO.unit
      // Reads need an open file after a promotion that failed.
      val reopenCandidate = stage.get.flatMap {
        case Stage.CandidateClosed =>
          openAt(candidate).flatMap(opened => stage.set(Stage.Candidate(opened)))
        case _ => IO.unit
      }
      // A cancel between a step and its stage would repeat the step.
      val advanceToCanonical =
        stage.get.flatMap(advance).onError { case _ => reopenCandidate.attempt.void }.uncancelable
      val exclusive =
        Resource.make(swapLock.acquireN(ConcurrentReaders))(_ =>
          swapLock.releaseN(ConcurrentReaders)
        )
      val replaceCanonical = exclusive.surround(
        tableReads.during(advanceToCanonical)(openedReads).attempt.flatMap {
          case Right(()) => IO.pure(Right(()))
          case Left(error) =>
            stage.get.map {
              case Stage.Candidate(_) | Stage.CandidateClosed =>
                Left(PromotionFailure.NotWritten(error))
              case Stage.Moved | Stage.Unsynced(_) | Stage.Canonical(_) =>
                Left(PromotionFailure.OutcomeUnknown(error))
            }
        }
      )
      new CandidateEventStore(Delegating(stage, swapLock, tableReads), replaceCanonical)

  private val ConcurrentReaders = Long.MaxValue

  // Checkpoint first: the main file alone lacks commits still in the WAL.
  private def copyFile(from: Path, to: Path): Unit =
    sqliteFiles(to).foreach(Files.deleteIfExists(_): Unit)
    if Files.exists(from) then
      checkpointIntoMainFile(from)
      Files.copy(from, to): Unit

  private def moveOver(candidate: Path, canonical: Path): Unit =
    checkpointIntoMainFile(candidate)
    sqliteFiles(canonical).drop(1).foreach(Files.deleteIfExists(_): Unit)
    Files.move(
      candidate,
      canonical,
      StandardCopyOption.ATOMIC_MOVE,
      StandardCopyOption.REPLACE_EXISTING
    ): Unit

  private[store] def syncDirectoryOf(path: Path): Unit =
    val directory = FileChannel.open(path.toAbsolutePath.getParent, StandardOpenOption.READ)
    try directory.force(true)
    finally directory.close()

  private def checkpointIntoMainFile(path: Path): Unit =
    val config = SQLiteConfig()
    config.resetOpenMode(SQLiteOpenMode.CREATE)
    val connection = config.createConnection(s"jdbc:sqlite:$path")
    try
      val statement = connection.createStatement()
      try
        val result = statement.executeQuery("PRAGMA wal_checkpoint(TRUNCATE)")
        val (busy, logFrames, checkpointedFrames) =
          (result.getInt(1), result.getInt(2), result.getInt(3))
        if busy != 0 || logFrames != checkpointedFrames then
          throw IllegalStateException(
            s"checkpoint of $path was partial: busy=$busy log=$logFrames " +
              s"checkpointed=$checkpointedFrames"
          )
      finally statement.close()
    finally connection.close()

  private[store] def sqliteFiles(path: Path): List[Path] =
    List("", "-wal", "-shm").map(suffix => path.resolveSibling(s"${path.getFileName}$suffix"))

  private def currentStore(stage: Ref[IO, Stage]): IO[EventStore] = stage.get.flatMap {
    case Stage.Candidate(opened) => IO.pure(opened.store)
    case Stage.Unsynced(opened) => IO.pure(opened.store)
    case Stage.Canonical(opened) => IO.pure(opened.store)
    case Stage.CandidateClosed | Stage.Moved =>
      IO.raiseError(IllegalStateException("the event store failed to become canonical"))
  }

  private final class Delegating(
      stage: Ref[IO, Stage],
      swapLock: Semaphore[IO],
      private[marcel] val tableReads: TableReads
  ) extends EventStore:
    private def withStore[A](read: EventStore => IO[A]): IO[A] =
      swapLock.permit.surround(currentStore(stage).flatMap(read))

    def readAll: IO[List[Event]] = withStore(_.readAll)

    def append(events: List[Event]): IO[Option[(Long, Long)]] = withStore(_.append(events))

    def eventsSince(cursor: EventId): IO[Option[List[Event]]] = withStore(_.eventsSince(cursor))

    private[marcel] def readRecordHistory[E](
        entityDef: EntityDef[E],
        ref: RefTo[E],
        cursor: EventId
    ): IO[List[Event]] = withStore(_.readRecordHistory(entityDef, ref, cursor))

    private[marcel] def readCommand(id: ClientReqId): IO[Option[List[Event]]] =
      withStore(_.readCommand(id))

    private[marcel] def positionOf(cursor: EventId): IO[Option[Long]] =
      withStore(_.positionOf(cursor))

    private[marcel] def eventCount: IO[Long] = withStore(_.eventCount)

    private[marcel] def readPage(afterSeq: Long, limit: Int): IO[List[(Long, Event)]] =
      withStore(_.readPage(afterSeq, limit))

    private[marcel] def readAdminPage(
        durableCursor: EventId,
        query: Runtime.OperatorEventLogQuery
    ): IO[List[(Long, Event)]] = withStore(_.readAdminPage(durableCursor, query))

    def replaceAfter(seq: Long, events: Stream[IO, Event]): IO[Unit] =
      withStore(_.replaceAfter(seq, events))

    private[marcel] def entityTables(tables: EntityTables): EntityTableRepo = new EntityTableRepo:
      def position: IO[Either[EntityTableRepo.Unusable, EventId]] =
        withStore(_.entityTables(tables).position)
      def clear: IO[Unit] = withStore(_.entityTables(tables).clear)
      def rowsWithoutTable: IO[RawDb] = withStore(_.entityTables(tables).rowsWithoutTable)
      def save(base: EventId, state: CommittedState, changed: Set[RowKey]): IO[Unit] =
        withStore(_.entityTables(tables).save(base, state, changed))
      def addIndexes: IO[Unit] = withStore(_.entityTables(tables).addIndexes)
      def record(commit: Commit): IO[Unit] = withStore(_.entityTables(tables).record(commit))
      def compare(state: CommittedState): IO[EntityTableRepo.Comparison] =
        withStore(_.entityTables(tables).compare(state))
