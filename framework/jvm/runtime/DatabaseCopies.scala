package marcel.runtime

import marcel.core.EventId
import marcel.runtime.db.TablesStamp
import marcel.runtime.store.*
import marcel.runtime.store.DatabaseFile.Unusable

import cats.effect.IO
import cats.syntax.all.*

import java.nio.file.{Files, Path}

/** Keeps a copy of an app's database file in S3 and starts from it, so that a boot reads only the
  * end of the canonical log. The log stays the source: without a usable copy, boot reads it whole.
  */
private[marcel] final class DatabaseCopies(
    appName: Option[String],
    appId: String,
    dbPath: Path,
    schedule: DatabaseCopySchedule,
    usableBytes: IO[Long],
    s3log: S3EventLog
):
  private val copyStore = s3log.databaseCopies(appId)

  /** Leaves the file at `dbPath`, whose store is closed, ready to follow the canonical log from the
    * returned anchor, or from its start when there is none. The local file wins over a copy unless
    * it is far behind. It only reads S3, and `dbPath` belongs to this process alone. A caller
    * without the app's lease calls it again for the same file once it holds the lease.
    */
  def prepareFile: IO[Option[LogAnchor]] =
    (DatabaseFile.anchorOf(dbPath), latestCopy).flatMapN { (local, copy) =>
      val useLocal =
        orLogged("local database file", local.flatTraverse(checked)).flatTap(
          _.traverse_(anchor =>
            line(s"boot: going on from the local database file at seq ${anchor.seq}")
          )
        )
      val useCopy = orLogged("database copy", copy.flatTraverse(restore))
      val isLocalFarBehind = (local, copy)
        .mapN((anchor, found) => schedule.isFarBehind(anchor.seq, found.anchor.seq))
        .contains(true)
      val chosen =
        if isLocalFarBehind then firstOf(useCopy, useLocal) else firstOf(useLocal, useCopy)
      val mustDeleteLocal = local.left.exists(!_.canBeOpened)
      chosen.flatTap(anchor =>
        IO.whenA(anchor.isEmpty && mustDeleteLocal)(DatabaseFile.delete(dbPath))
      )
    }

  /** Looks at the log on the schedule, and replaces the copy when it is due. `stamp` names the code
    * that computes this runtime's tables, and `seqOf` finds an event in its log. Start it only
    * after promotion: until then the file holds boot events that S3 lacks. A failure is logged, and
    * the next look tries again.
    */
  def keepRecent(
      stamp: Option[TablesStamp],
      isWriter: IO[Boolean],
      writerEpoch: IO[Long],
      eventCount: IO[Long],
      seqOf: EventId => IO[Option[Long]]
  ): IO[Nothing] =
    def isOfThisLog(copy: DatabaseCopy): IO[Boolean] =
      seqOf(copy.anchor.eventId).map(_.contains(copy.anchor.seq))
    val replaceIfDue =
      for
        latest <- copyStore.latest
        current <- latest.flatMap(_.copy.toOption).filterA(isOfThisLog)
        count <- eventCount
        _ <- IO.whenA(schedule.isDue(count, stamp, current))(
          writerEpoch.flatMap(replaceCopy(_, latest, isWriter))
        )
      yield ()
    val look = isWriter
      .ifM(replaceIfDue, IO.unit)
      .handleErrorWith(error => line(s"database copy: failed: $error"))
    IO.sleep(schedule.firstCheck) *> (look *> IO.sleep(schedule.checkEvery)).foreverM

  private def firstOf(
      first: IO[Option[LogAnchor]],
      second: IO[Option[LogAnchor]]
  ): IO[Option[LogAnchor]] =
    first.flatMap(_.fold(second)(anchor => IO.pure(Some(anchor))))

  private def orLogged(
      name: String,
      anchor: IO[Either[Unusable, LogAnchor]]
  ): IO[Option[LogAnchor]] =
    anchor.flatMap {
      case Right(found) => IO.pure(Some(found))
      case Left(reason) => line(s"boot: the $name is not used: $reason").as(None)
    }

  private def checked(anchor: LogAnchor): IO[Either[Unusable, LogAnchor]] =
    s3log.holds(appId, anchor).attempt.map {
      case Right(true) => Right(anchor)
      case Right(false) => Left(Unusable.NotInCanonicalLog(anchor))
      case Left(error) => Left(Unusable.S3Failed(error))
    }

  private def latestCopy: IO[Either[Unusable, DatabaseCopy]] =
    copyStore.latest.attempt.map {
      case Right(Some(published)) => published.copy
      case Right(None) => Left(Unusable.Missing)
      case Left(error) => Left(Unusable.S3Failed(error))
    }

  // A writer that is stopping can replace the copy during a download.
  private def restore(copy: DatabaseCopy): IO[Either[Unusable, LogAnchor]] =
    restoreOnce(copy).flatMap {
      case Left(reason: Unusable.Unreadable) =>
        latestCopy.flatMap {
          case Right(newer) if newer.id != copy.id => restoreOnce(newer)
          case _ => IO.pure(Left(reason))
        }
      case result => IO.pure(result)
    }

  private def restoreOnce(copy: DatabaseCopy): IO[Either[Unusable, LogAnchor]] =
    checked(copy.anchor).flatMap(
      _.flatTraverse(anchor =>
        download(copy).attempt.map(_.bimap(Unusable.Unreadable(_), _ => anchor))
      )
    )

  private def download(copy: DatabaseCopy): IO[Unit] =
    DatabaseFile
      .scratch(dbPath, "restore")
      .use(file => copyStore.download(copy, file) *> DatabaseFile.replace(dbPath, file))
      .timed
      .flatMap((took, _) =>
        line(
          s"boot: restored the database copy at seq ${copy.anchor.seq} " +
            s"(${copy.fileBytes} bytes) in ${took.toMillis}ms"
        )
      )

  private def replaceCopy(
      writerEpoch: Long,
      latest: Option[DatabaseCopyStore.Published],
      isWriter: IO[Boolean]
  ): IO[Unit] =
    DatabaseFile.scratch(dbPath, "copy").use { file =>
      val publishCopy = DatabaseFile
        .copy(dbPath, file, schedule.bytesPerSecond)
        .flatMap(
          _.traverse(
            copyStore.publish(file, _, writerEpoch, latest, isWriter, schedule.bytesPerSecond)
          )
        )
        .timed
        .flatMap {
          case (took, Some(copy)) =>
            line(
              s"database copy: saved seq ${copy.anchor.seq} (${copy.fileBytes} bytes) " +
                s"in ${took.toMillis}ms"
            )
          case (_, None) =>
            line("database copy: skipped, the entity tables stand at no event of the log")
        }
      hasRoom.ifM(publishCopy, line("database copy: skipped, the disk has no room for it"))
    }

  private def hasRoom: IO[Boolean] =
    (usableBytes, IO.blocking(Files.size(dbPath))).mapN((usable, size) => usable > size * 2)

  private def line(text: String): IO[Unit] = MarcelLog.line(appName, text)
