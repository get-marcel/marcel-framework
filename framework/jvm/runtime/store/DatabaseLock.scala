package marcel.runtime.store

import cats.effect.{IO, Resource}
import cats.syntax.all.*

import java.nio.channels.{FileChannel, OverlappingFileLockException}
import java.nio.file.{Files, Path, StandardOpenOption}
import scala.concurrent.duration.*

/** Tells the processes of one machine who may prepare a database file, from before it exists until
  * its runtime closes. The operating system frees it when the process ends, and a copy of the disk
  * does not carry it.
  */
private[marcel] object DatabaseLock:
  private val RetryEvery = 1.second

  /** Holds the lock of the database at `path` as soon as no other process does. The value says
    * whether it got the lock at once. It makes the directory of `path`.
    */
  def hold(path: Path): Resource[IO, Boolean] =
    for
      channel <- Resource.fromAutoCloseable(IO.blocking(open(path)))
      isHeld <- Resource.eval(tryLock(channel))
      _ <- if isHeld then Resource.unit[IO] else lockLater(channel).background.void
    yield isHeld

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
