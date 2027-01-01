package marcel.test

import cats.data.NonEmptyList
import cats.effect.{IO, Ref}
import marcel.core.Event
import marcel.runtime.*
import marcel.runtime.store.*

import java.util.concurrent.TimeoutException
import scala.concurrent.duration.*

private[test] final class InMemoryS3Ops private (
    objects: Ref[IO, Map[String, (Array[Byte], String)]],
    etags: Ref[IO, Int]
) extends S3Ops:
  def put(key: String, bytes: Array[Byte], pre: Precondition): IO[Either[S3Failure, String]] =
    etags.modify(count => (count + 1, s"etag-${count + 1}")).flatMap { newEtag =>
      objects.modify { stored =>
        val current = stored.get(key)
        val written = stored + (key -> (bytes, newEtag))
        pre match
          case Precondition.Always => (written, Right(newEtag))
          case Precondition.IfAbsent =>
            if current.isDefined then (stored, Left(S3Failure.PreconditionFailed))
            else (written, Right(newEtag))
          case Precondition.IfMatch(etag) =>
            current match
              case Some((_, currentEtag)) if currentEtag == etag => (written, Right(newEtag))
              case Some(_) => (stored, Left(S3Failure.PreconditionFailed))
              case None => (stored, Left(S3Failure.Rejected(404, "NoSuchKey")))
      }
    }
  def get(key: String): IO[Either[S3Failure, Option[(Array[Byte], String)]]] =
    stored(key).map(Right(_))
  def stored(key: String): IO[Option[(Array[Byte], String)]] = objects.get.map(_.get(key))
  def list(prefix: String): IO[List[String]] =
    objects.get.map(_.keys.filter(_.startsWith(prefix)).toList.sorted)
  def deleteAll(keys: List[String]): IO[Unit] = objects.update(_ -- keys)
  def location: IO[Either[S3Failure, BucketLocation]] =
    IO.pure(Right(BucketLocation.StronglyConsistent))
  def until(deadline: RetryDeadline): S3Ops = this

private[test] object InMemoryS3Ops:
  def fresh: IO[(S3EventLog, InMemoryS3Ops)] =
    for
      objects <- Ref.of[IO, Map[String, (Array[Byte], String)]](Map.empty)
      etags <- Ref.of[IO, Int](0)
      ops = new InMemoryS3Ops(objects, etags)
    yield (logOver(ops), ops)

  def logOver(ops: S3Ops): S3EventLog = S3EventLog.over(ops)

private[test] val NoHeadCapacity: HeadCapacity = HeadCapacity(events = 0, bytes = 0)

private[test] def logged(firstSeq: Long, events: List[Event]): LoggedEvents =
  LoggedEvents(firstSeq, NonEmptyList.fromListUnsafe(events))

private[test] def usableHead(bytes: Array[Byte]): HeadBody =
  HeadBody.parse(bytes).fold(reason => throw AssertionError(s"HEAD: $reason"), identity)

extension (ops: S3Ops)
  /** A segment as release 0.0.1 stores it. */
  private[test] def putPlainSegment(
      uuid: String,
      epoch: Long,
      firstSeq: Long,
      events: List[Event]
  ): IO[Unit] =
    val segment = SegmentBody.of(logged(firstSeq, events))
    ops
      .put(
        s"$uuid/$epoch/seg-${segment.firstSeq}-${segment.lastSeq}.ndjson",
        SegmentEncoding.Plain.encode(segment.lines.iterator),
        Precondition.IfAbsent
      )
      .flatMap(S3Failure.orRaise("store a plain segment"))
      .void

extension (log: S3EventLog)
  private[test] def shipPath: IO[ShipCalls] =
    IO.monotonic.map(now => log.until(RetryDeadline(now + 1.minute)))

  private[test] def readContiguousTail(uuid: String): IO[List[Event]] =
    log.canonicalEvents(uuid).compile.toList

  private[test] def claimHeadAt(
      uuid: String,
      epoch: Long,
      durableTailSeq: Long
  ): IO[Either[S3Failure, Head]] =
    log.claimHead(uuid, epoch).flatMap {
      case Right(head) if head.lastSeq < durableTailSeq =>
        shipPath.flatMap(
          _.replaceHead(
            uuid,
            head,
            HeadBody.ofSegments(epoch, durableTailSeq, SegmentEncoding.Gzip)
          )
        )
      case claimed => IO.pure(claimed)
    }

  // A claim refuses segments without a HEAD, so create one first.
  private[test] def seedSegment(
      uuid: String,
      epoch: Long,
      firstSeq: Long,
      lastSeq: Long,
      events: List[Event]
  ): IO[Either[S3Failure, Unit]] =
    val segment = SegmentBody.of(logged(firstSeq, events))
    require(segment.lastSeq == lastSeq, s"${events.size} events do not end at seq $lastSeq")
    shipPath.flatMap(calls =>
      calls.readHead(uuid).flatMap {
        case Right(None) => log.claimHead(uuid, epoch = 0L).void
        case _ => IO.unit
      } *> calls.shipSegment(uuid, epoch, segment, SegmentEncoding.Gzip)
    )

  private[test] def advanceHead(
      uuid: String,
      head: Head,
      lastSeq: Long,
      encoding: SegmentEncoding = SegmentEncoding.Gzip
  ): IO[Either[S3Failure, Head]] =
    shipPath.flatMap(
      _.replaceHead(uuid, head, HeadBody.ofSegments(head.epoch, lastSeq, encoding))
    )

  private[test] def acquireOrFail(
      uuid: String,
      holder: String,
      nowMs: Long,
      ttlMs: Long
  ): IO[AcquireOutcome] =
    log.acquireLease(uuid, holder, nowMs, ttlMs).flatMap {
      case Right(outcome) => IO.pure(outcome)
      case Left(failure) => IO.raiseError(AssertionError(s"acquiring LEASE failed: $failure"))
    }

private[test] final class FaultyS3Ops(
    inner: S3Ops,
    fault: FaultyS3Ops.Call => IO[FaultyS3Ops.Fault],
    deadline: Option[RetryDeadline] = None
) extends S3Ops:
  import FaultyS3Ops.*

  private def bounded[A](call: IO[Either[S3Failure, A]]): IO[Either[S3Failure, A]] =
    deadline.fold(call)(until =>
      IO.monotonic.map(until.usableTimeAt).flatMap {
        case None => IO.pure(Left(S3Failure.DeadlinePassed))
        case Some(timeLeft) => call.timeoutTo(timeLeft, IO.pure(Left(timedOut)))
      }
    )

  def put(key: String, bytes: Array[Byte], pre: Precondition): IO[Either[S3Failure, String]] =
    bounded(fault(Call.Put(key)).flatMap {
      case Fault.Pass => inner.put(key, bytes, pre)
      case Fault.Fail(failure) => IO.pure(Left(failure))
      case Fault.ApplyThenFail(failure) => inner.put(key, bytes, pre).as(Left(failure))
      case Fault.FailThenApply(failure, after) =>
        (IO.sleep(after) *> inner.put(key, bytes, pre)).start.as(Left(failure))
      case Fault.Slow(by) => IO.sleep(by) *> inner.put(key, bytes, pre)
    })
  def get(key: String): IO[Either[S3Failure, Option[(Array[Byte], String)]]] =
    bounded(fault(Call.Get(key)).flatMap {
      case Fault.Pass => inner.get(key)
      case Fault.Fail(failure) => IO.pure(Left(failure))
      case Fault.ApplyThenFail(failure) => inner.get(key).as(Left(failure))
      case Fault.FailThenApply(failure, _) => IO.pure(Left(failure))
      case Fault.Slow(by) => IO.sleep(by) *> inner.get(key)
    })
  def list(prefix: String): IO[List[String]] = inner.list(prefix)
  def deleteAll(keys: List[String]): IO[Unit] = inner.deleteAll(keys)
  def location: IO[Either[S3Failure, BucketLocation]] = inner.location
  def until(deadline: RetryDeadline): S3Ops =
    FaultyS3Ops(inner.until(deadline), fault, Some(deadline))

private[test] object FaultyS3Ops:
  enum Call:
    case Put(objectKey: String)
    case Get(objectKey: String)

    def key: String = this match
      case Put(objectKey) => objectKey
      case Get(objectKey) => objectKey

    def isSegment: Boolean = key.contains("/seg-")
    def isHead: Boolean = key.endsWith("/HEAD")
    def isLease: Boolean = key.endsWith("/LEASE")

  enum Fault:
    case Pass
    case Fail(failure: S3Failure)
    case ApplyThenFail(failure: S3Failure)
    case FailThenApply(failure: S3Failure, after: FiniteDuration)
    case Slow(by: FiniteDuration)

  val down: S3Failure = S3Failure.Inconclusive(RuntimeException("S3 is down"))

  val timedOut: S3Failure = S3Failure.Inconclusive(TimeoutException("the call deadline passed"))

  def over(inner: S3Ops)(fault: Call => IO[Fault]): S3EventLog =
    InMemoryS3Ops.logOver(FaultyS3Ops(inner, fault))
