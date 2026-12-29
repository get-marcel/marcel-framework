package marcel.runtime.store

import marcel.runtime.MarcelLog

import cats.effect.{IO, Poll, Resource}

import java.nio.channels.FileChannel
import java.nio.file.{Files, Path, StandardOpenOption}
import java.util.concurrent.ConcurrentHashMap
import scala.concurrent.duration.*

/** The right of one holder on a machine at a time to prepare and open the database at `path`. The
  * operating system frees it when the process ends, and a copy of the disk does not carry it.
  */
private[marcel] final class DatabaseLock private (
    val path: Path,
    lockFile: Path,
    channel: FileChannel
):
  /** Gives the right up early. Releasing it again does nothing. */
  def release: IO[Unit] = IO.blocking {
    if channel.isOpen then
      channel.close()
      DatabaseLock.heldHere.remove(lockFile): Unit
  }

private[marcel] object DatabaseLock:
  private val RetryEvery = 250.millis

  // On Linux, closing any channel on a file frees the process's lock on it.
  private val heldHere = ConcurrentHashMap.newKeySet[Path]()

  /** Waits until nobody else has the lock of the database at `path`, and says so in the log. It
    * makes the directory of `path`.
    */
  def hold(path: Path, appName: Option[String]): Resource[IO, DatabaseLock] =
    val logWait = MarcelLog.line(
      appName,
      "boot: another process of this machine is preparing or opening the database; waiting for it"
    )
    Resource.eval(lockFileOf(path)).flatMap { lockFile =>
      val tryHold = tryLock(lockFile).map(_.map(DatabaseLock(path, lockFile, _)))
      def holdLater(poll: Poll[IO]): IO[DatabaseLock] =
        poll(IO.sleep(RetryEvery)) *> tryHold.flatMap(_.fold(holdLater(poll))(IO.pure))
      Resource.makeFull[IO, DatabaseLock](poll =>
        tryHold.flatMap(_.fold(logWait *> holdLater(poll))(IO.pure))
      )(_.release)
    }

  private def lockFileOf(path: Path): IO[Path] = IO.blocking {
    val directory = Files.createDirectories(path.toAbsolutePath.getParent)
    directory.toRealPath().resolve(s"${path.getFileName}.lock")
  }

  private def tryLock(lockFile: Path): IO[Option[FileChannel]] =
    IO(heldHere.add(lockFile)).ifM(
      IO.blocking(lockedChannel(lockFile))
        .attempt
        .flatTap {
          case Right(Some(_)) => IO.unit
          case _ => IO(heldHere.remove(lockFile))
        }
        .rethrow,
      IO.none
    )

  private def lockedChannel(lockFile: Path): Option[FileChannel] =
    val channel =
      FileChannel.open(lockFile, StandardOpenOption.CREATE, StandardOpenOption.WRITE)
    val isLocked = channel.tryLock() != null
    if !isLocked then channel.close()
    Option.when(isLocked)(channel)
