package marcel.runtime.store

import marcel.runtime.*

import marcel.core.*

import cats.effect.std.{Queue, Semaphore}
import cats.effect.kernel.Poll
import cats.data.NonEmptyList
import cats.effect.{Deferred, IO, Ref, Resource}
import cats.syntax.all.*

/** Returns only after the committed batch is durable in the canonical log. */
trait Shipper:
  def ship(firstSeq: Long, lastSeq: Long, events: List[Event]): IO[Unit]

object Shipper:

  /** SQLite's local fsync is canonical when no remote log is configured. */
  val noop: Shipper = new Shipper:
    def ship(firstSeq: Long, lastSeq: Long, events: List[Event]): IO[Unit] = IO.unit

/** The logged part of a commit: `events` fill `firstSeq` to `lastSeq`. */
private final case class LoggedEvents(firstSeq: Long, lastSeq: Long, events: List[Event])

private final case class ShipEntry[A](
    logged: Option[LoggedEvents],
    commit: Commit,
    done: Deferred[IO, Either[Throwable, A]]
)

/** Bounded admission and FIFO publication for durable and live-only writer handoffs. Commits that
  * arrive while one ships leave together in the next ship, and succeed or fail with it.
  */
final class ShipQueue[A] private (
    queue: Queue[IO, ShipEntry[A]],
    admission: Semaphore[IO],
    dead: Ref[IO, Option[Throwable]],
    poison: RuntimeWritePoison,
    poisonFromBackground: Throwable => IO[Unit],
    shipper: Shipper,
    onDurable: Commit => IO[A],
    onLive: Commit => IO[A],
    maxInflight: Int
):

  /** Acquire before taking the writer lock. */
  def admit: IO[Unit] =
    IO.uncancelable(poll => admit(poll))

  // Keep permit ownership masked across the cancelable acquisition.
  private[marcel] def admit(
      poll: Poll[IO],
      beforeRawAcquire: IO[Unit] = IO.unit,
      afterRawAcquire: IO[Unit] = IO.unit
  ): IO[Unit] =
    poison.check *> beforeRawAcquire *> poll(admission.acquire) *>
      (afterRawAcquire *> poison.check).onError(_ => admission.release)

  /** Return admission only when no entry was enqueued. */
  def release: IO[Unit] = admission.release

  /** Hold all admission permits to observe a stable published boundary. */
  def idle: Resource[IO, Unit] =
    allPermits.evalTap(_ => dead.get.flatMap(_.fold(IO.unit)(IO.raiseError)))

  /** Runs `read` with nothing on its way to publication. */
  def settled[B](read: IO[B]): IO[B] = allPermits.surround(poison.check *> read)

  // One atomic acquire: two callers taking permits one by one could deadlock.
  private def allPermits: Resource[IO, Unit] =
    Resource.makeFull[IO, Unit](poll => poll(admission.acquireN(maxInflight.toLong)))(_ =>
      admission.releaseN(maxInflight.toLong)
    )

  /** Transfer one acquired admission permit; await the result outside the writer lock. `logged` is
    * the part of the commit that the log holds from `firstSeq` to `lastSeq`.
    */
  def enqueue(
      firstSeq: Long,
      lastSeq: Long,
      logged: List[Event],
      commit: Commit
  ): IO[Deferred[IO, Either[Throwable, A]]] =
    enqueueEntry(Some(LoggedEvents(firstSeq, lastSeq, logged)), commit)

  /** Ordered publication without calling the shipper or changing durable storage. */
  def enqueueLive(commit: Commit): IO[Deferred[IO, Either[Throwable, A]]] =
    enqueueEntry(None, commit)

  private def enqueueEntry(
      logged: Option[LoggedEvents],
      commit: Commit
  ): IO[Deferred[IO, Either[Throwable, A]]] =
    Deferred[IO, Either[Throwable, A]].flatMap { done =>
      val entry = ShipEntry(logged, commit, done)
      dead.get.flatMap {
        case Some(err) => failEntry(entry, err).as(done)
        case None =>
          queue.offer(entry) *> dead.get.flatMap {
            case Some(err) => failEntry(entry, err).as(done)
            case None => IO.pure(done)
          }
      }
    }

  private def loop: IO[Unit] =
    IO.uncancelable { poll =>
      poll(queue.take)
        .flatMap(first => queue.tryTakeN(None).map(NonEmptyList(first, _)))
        .flatMap(group => poll(processGroup(group)).onCancel(failAll(group, ShipQueue.Cancelled)))
    }.flatMap(_ => loop)

  private def processGroup(group: NonEmptyList[ShipEntry[A]]): IO[Unit] =

    // Live-only commits ahead of every logged one have nothing to wait for.
    val (unblocked, behindShip) = group.toList.span(_.logged.isEmpty)
    (unblocked.traverse_(publish) *> shipTogether(behindShip.flatMap(_.logged)) *>
      behindShip.traverse_(publish)).handleErrorWith { err =>
      // Poison is serialized with the writer before admission reopens.
      (poisonFromBackground(err) *>
        dead.set(Some(err)) *>
        failAll(group, err) *>
        drainFailing(err) *>
        IO.raiseError(err)).uncancelable
    }

  private def shipTogether(logged: List[LoggedEvents]): IO[Unit] =
    (logged.headOption, logged.lastOption).tupled.traverse_ { (first, last) =>
      shipper.ship(first.firstSeq, last.lastSeq, logged.flatMap(_.events))
    }

  private def publish(entry: ShipEntry[A]): IO[Unit] =
    entry.logged.fold(onLive(entry.commit))(_ => onDurable(entry.commit)).flatMap { result =>
      (admission.release *> entry.done.complete(Right(result)).void).uncancelable
    }

  private def failAll(group: NonEmptyList[ShipEntry[A]], err: Throwable): IO[Unit] =
    group.traverse_(failEntry(_, err))

  // Only the first failed completion releases the entry's permit.
  private def failEntry(e: ShipEntry[A], err: Throwable): IO[Unit] =
    e.done
      .complete(Left(err))
      .flatMap {
        case true => admission.release
        case false => IO.unit
      }
      .uncancelable

  private def drainFailing(err: Throwable): IO[Unit] =
    queue.tryTake.flatMap {
      case Some(e) => failEntry(e, err) *> drainFailing(err)
      case None => IO.unit
    }

object ShipQueue:

  /** Bounds fsynced batches exposed to box loss before canonical upload. */
  val DefaultMaxInflight = 1

  /** Fails in-flight waiters when the queue's resource closes. */
  val Cancelled: Throwable =
    new java.util.concurrent.CancellationException("ship queue shut down with a batch in flight")

  /** Owns the FIFO publisher fiber; callbacks finish before waiters succeed. */
  def start[A](
      shipper: Shipper,
      onDurable: Commit => IO[A],
      onLive: Commit => IO[A],
      maxInflight: Int = DefaultMaxInflight,
      sharedPoison: Option[RuntimeWritePoison] = None,
      poisonFromBackground: Option[Throwable => IO[Unit]] = None
  ): Resource[IO, ShipQueue[A]] =
    for
      queue <- Resource.eval(Queue.unbounded[IO, ShipEntry[A]])
      admission <- Resource.eval(Semaphore[IO](maxInflight.toLong))
      dead <- Resource.eval(Ref.of[IO, Option[Throwable]](None))
      poison <- Resource.eval(sharedPoison.fold(RuntimeWritePoison.create())(IO.pure))
      publishPoison = poisonFromBackground.getOrElse(poison.trip)
      sq = new ShipQueue(
        queue,
        admission,
        dead,
        poison,
        publishPoison,
        shipper,
        onDurable,
        onLive,
        maxInflight
      )
      _ <- sq.loop.onCancel(dead.set(Some(Cancelled)) *> sq.drainFailing(Cancelled)).background
    yield sq
