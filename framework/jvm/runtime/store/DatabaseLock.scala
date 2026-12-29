package marcel.runtime.store

import marcel.runtime.MarcelLog

import cats.effect.{IO, Resource}

import java.nio.channels.{FileChannel, OverlappingFileLockException}
import java.nio.file.{Files, Path, StandardOpenOption}
import scala.concurrent.duration.*

/** Lets one process of a machine at a time prepare and open a database file. The operating system
  * frees the lock when the process ends, and a copy of the disk does not carry it. A process must
  * not ask twice for one path at a time: on Linux, giving up the second wait frees the first lock.
  */
private[marcel] object DatabaseLock:
  private val RetryEvery = 250.millis

  /** Waits until no other process has the lock of the database at `path`, and says so in the log.
    * The value releases the lock early; releasing it again does nothing. It makes the directory of
    * `path`.
    */
  def hold(path: Path, appName: Option[String]): Resource[IO, IO[Unit]] =
    val logWait =
      MarcelLog.line(appName, "boot: another process of this machine is starting; waiting for it")
    Resource
      .fromAutoCloseable(IO.blocking(open(path)))
      .evalTap(channel => tryLock(channel).ifM(IO.unit, logWait *> lockLater(channel)))
      .map(channel => IO.blocking(channel.close()))

  private def open(path: Path): FileChannel =
    Files.createDirectories(path.toAbsolutePath.getParent): Unit
    FileChannel.open(
      path.resolveSibling(s"${path.getFileName}.lock"),
      StandardOpenOption.CREATE,
      StandardOpenOption.WRITE
    )

  private def lockLater(channel: FileChannel): IO[Unit] =
    IO.sleep(RetryEvery) *> tryLock(channel).ifM(IO.unit, lockLater(channel))

  private def tryLock(channel: FileChannel): IO[Boolean] =
    IO.blocking(channel.tryLock() != null).recover { case _: OverlappingFileLockException => false }
