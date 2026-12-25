package marcel.runtime.store

import marcel.runtime.*

import cats.effect.{Deferred, IO, Ref}
import cats.syntax.all.*

/** One-way, first-error-wins write fence for a runtime instance.
  *
  * The poison is deliberately process-local: recovery constructs a fresh Runtime and replays the
  * durable log. `trip` publishes the fence in the Ref before completing either fatal signal, so a
  * writer can never observe the signal without the admission checks already being closed.
  */
private[marcel] final class RuntimeWritePoison private (
    cause: Ref[IO, Option[Throwable]],
    fatal: Deferred[IO, Throwable],
    externalFatal: Option[Deferred[IO, Throwable]]
):
  def trip(error: Throwable): IO[Unit] =
    cause
      .modify {
        case None => (Some(error), true)
        case current => (current, false)
      }
      .flatMap {
        case true =>
          fatal.complete(error).void *>
            externalFatal.traverse_(_.complete(error).void)
        case false => IO.unit
      }
      .uncancelable

  def check: IO[Unit] =
    cause.get.flatMap {
      case None => IO.unit
      case Some(error) => IO.raiseError(Runtime.WritePoisonedException(error))
    }

  def await: IO[Throwable] = fatal.get

private[marcel] object RuntimeWritePoison:
  def create(externalFatal: Option[Deferred[IO, Throwable]] = None): IO[RuntimeWritePoison] =
    for
      cause <- Ref.of[IO, Option[Throwable]](None)
      fatal <- Deferred[IO, Throwable]
    yield new RuntimeWritePoison(cause, fatal, externalFatal)
