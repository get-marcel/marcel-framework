package marcel.test

import cats.effect.{ExitCode, IO, IOApp}
import cats.syntax.all.*
import marcel.runtime.store.{DatabaseLock, EventStore}

import java.nio.file.Path

/** A process that has the lock and the store of the database at its argument until it is killed. */
object DatabaseHolder extends IOApp:
  val Ready = "ready"

  def run(args: List[String]): IO[ExitCode] =
    val path = Path.of(args.head)
    (DatabaseLock.hold(path, appName = None) *> EventStore.open(path))
      .surround(IO.println(Ready) *> IO.never)
