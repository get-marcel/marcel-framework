package marcel.runtime

import marcel.runtime.store.*

import cats.effect.IO
import cats.syntax.all.*

import java.nio.file.{Files, Path}

/** Keeps a copy of an app's database file in S3 and starts from it, so that a boot reads only the
  * end of the canonical log. The log stays the source: without a usable copy, boot reads it whole.
  */
private[marcel] final class DatabaseCopies(
    appName: Option[String],
    dbPath: Path,
    appId: String,
    log: S3EventLog
):
  private val copies = log.databaseCopies(appId)

  /** Leaves the file at `dbPath`, whose store is closed, ready to follow the log from the returned
    * anchor, or from its start when there is none. The caller holds the app's lease.
    */
  def prepareFile: IO[Option[LogAnchor]] =
    localAnchor.flatMap {
      case Some(anchor) => IO.pure(Some(anchor))
      case None =>
        restore.handleErrorWith(error =>
          line(s"boot: the database copy is not usable, reading the whole log: $error").as(None)
        )
    }

  /** Looks at the log on `schedule`, and replaces the copy when it is due. Failures are logged, and
    * the next look tries again.
    */
  def keepRecent(
      schedule: DatabaseCopySchedule,
      wereTablesRebuilt: Boolean,
      isWriter: IO[Boolean],
      writerEpoch: IO[Long],
      eventCount: IO[Long]
  ): IO[Nothing] =
    def isDue(isOutdated: Boolean, count: Long, latest: Option[DatabaseCopyStore.Published]) =
      (isOutdated && schedule.isLongEnough(count)) ||
        schedule.isDue(count, latest.flatMap(_.copy).map(_.anchor.seq))

    // Returns whether the copy is still outdated.
    def look(isOutdated: Boolean): IO[Boolean] =
      eventCount.flatMap { count =>
        if !schedule.isLongEnough(count) then IO.pure(isOutdated)
        else
          copies.latest.flatMap(latest =>
            if isDue(isOutdated, count, latest) then
              writerEpoch.flatMap(replaceCopy(_, latest)).map(!_)
            else IO.pure(isOutdated)
          )
      }

    def lookAgain(isOutdated: Boolean): IO[Nothing] =
      isWriter
        .ifM(look(isOutdated), IO.pure(isOutdated))
        .handleErrorWith(error => line(s"database copy: failed: $error").as(isOutdated))
        .flatMap(next => IO.sleep(schedule.checkEvery) >> lookAgain(next))

    IO.sleep(schedule.firstCheck) >> lookAgain(wereTablesRebuilt)

  private def localAnchor: IO[Option[LogAnchor]] =
    DatabaseFile
      .anchorOf(dbPath)
      .flatMap(_.filterA(log.holds(appId, _)))
      .handleErrorWith(error =>
        line(s"boot: the local database file is not usable: $error").as(None)
      )

  private def restore: IO[Option[LogAnchor]] =
    copies.latest
      .map(_.flatMap(_.copy))
      .flatMap(_.filterA(copy => log.holds(appId, copy.anchor)))
      .flatMap(_.traverse(copy => restoreFrom(copy).as(copy.anchor)))

  private def restoreFrom(copy: DatabaseCopy): IO[Unit] =
    DatabaseFile
      .scratch(dbPath, "restore")
      .use(file => copies.download(copy, file) *> DatabaseFile.replace(dbPath, file))
      .timed
      .flatMap((took, _) =>
        line(
          s"boot: restored the database copy at seq ${copy.anchor.seq} " +
            s"(${copy.fileBytes} bytes) in ${took.toMillis}ms"
        )
      )

  private def replaceCopy(
      writerEpoch: Long,
      latest: Option[DatabaseCopyStore.Published]
  ): IO[Boolean] =
    hasRoom.flatMap {
      case false => line("database copy: skipped, the disk has no room for it").as(false)
      case true =>
        DatabaseFile
          .scratch(dbPath, "copy")
          .use(file =>
            DatabaseFile
              .copy(dbPath, file)
              .flatMap(_.traverse(copies.publish(file, _, writerEpoch, latest)))
          )
          .timed
          .flatMap((took, published) =>
            published
              .flatMap(_.copy)
              .traverse(copy =>
                line(
                  s"database copy: saved seq ${copy.anchor.seq} (${copy.fileBytes} bytes) " +
                    s"in ${took.toMillis}ms"
                )
              )
              .map(_.isDefined)
          )
    }

  private def hasRoom: IO[Boolean] = IO.blocking {
    val directory = Files.getFileStore(dbPath.toAbsolutePath.getParent)
    directory.getUsableSpace > Files.size(dbPath) * 2
  }

  private def line(text: String): IO[Unit] = MarcelLog.line(appName, text)
