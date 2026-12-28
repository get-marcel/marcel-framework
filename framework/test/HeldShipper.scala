package marcel.test

import cats.effect.{Deferred, FiberIO, IO, Ref}
import marcel.boot.RuntimeOptions
import marcel.core.Event
import marcel.runtime.store.Shipper

/** Confirms every upload at once until `pend`, whose upload stays open until `release` or `fail`.
  */
final class HeldShipper private (
    isHolding: Ref[IO, Boolean],
    reached: Deferred[IO, Unit],
    queued: Deferred[IO, Unit],
    ended: Deferred[IO, Either[Throwable, Unit]]
) extends Shipper:
  def ship(firstSeq: Long, lastSeq: Long, events: List[Event]): IO[Unit] =
    isHolding.get.flatMap(IO.whenA(_)(reached.complete(()) *> ended.get.rethrow))

  /** Starts `write` and returns once its upload is open. */
  def pend[A](write: IO[A]): IO[FiberIO[A]] =
    isHolding.set(true) *> write.start.flatTap(started =>
      IO.race(started.joinWithNever, reached.get)
    )

  /** Returns once something waits for its turn at the writer behind the open upload. */
  def awaitQueued: IO[Unit] = queued.get

  def holding[A, C, E](options: RuntimeOptions[A, C, E]): RuntimeOptions[A, C, E] =
    options.copy(
      shipperOverride = Some(this),
      beforeShipQueueAdmission =
        reached.tryGet.flatMap(open => IO.whenA(open.isDefined)(queued.complete(()).void))
    )

  def release: IO[Unit] = ended.complete(Right(())).void

  def fail(error: Throwable): IO[Unit] = ended.complete(Left(error)).void

  def during[A, P](write: IO[A])(whilePending: IO[P]): IO[(A, P)] =
    for
      written <- pend(write)
      pending <- whilePending.guarantee(release)
      result <- written.joinWithNever
    yield (result, pending)

  def around[A](write: IO[Any])(read: IO[A]): IO[(A, A)] =
    during(write)(read).flatMap((_, pending) => read.map(pending -> _))

object HeldShipper:
  def create: IO[HeldShipper] =
    for
      isHolding <- Ref.of[IO, Boolean](false)
      reached <- Deferred[IO, Unit]
      queued <- Deferred[IO, Unit]
      ended <- Deferred[IO, Either[Throwable, Unit]]
    yield HeldShipper(isHolding, reached, queued, ended)
