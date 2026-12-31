package marcel.runtime.store

import cats.effect.{IO, Ref}
import marcel.core.Event

import scala.concurrent.duration.*

enum ShipStop:
  case HeadTakenOver(ourEpoch: Long, head: Head)

  case HeadMissing

  /** HEAD is on our epoch with a new ETag, but not at the batch's last seq. */
  case HeadMoved(expected: Head, found: Head)

  case HeadBehindChain(headLastSeq: Long, chainEnd: Long)

  /** HEAD holds events past the chain end, so it cannot be lowered. */
  case HeadPastChain(head: Head, chainEnd: Long)

  case HeadNotLowered(head: Head, chainEnd: Long, failure: S3Failure)

  case HeadUnreadable(error: Throwable)

  case Refused(failure: S3Failure.Rejected)

  case OutOfTime(budget: FiniteDuration, lastFailure: S3Failure)

  def cause: Option[Throwable] = this match
    case HeadNotLowered(_, _, failure) => failure.cause
    case HeadUnreadable(error) => Some(error)
    case OutOfTime(_, lastFailure) => lastFailure.cause
    case HeadTakenOver(_, _) | HeadMissing | HeadMoved(_, _) | HeadBehindChain(_, _) |
        HeadPastChain(_, _) | Refused(_) =>
      None

  override def toString: String = this match
    case HeadTakenOver(ourEpoch, head) =>
      s"HEAD belongs to epoch ${head.epoch} at seq ${head.lastSeq}; this writer holds $ourEpoch"
    case HeadMissing => "HEAD is missing"
    case HeadMoved(expected, found) =>
      s"HEAD moved to seq ${found.lastSeq} on epoch ${found.epoch}; expected seq ${expected.lastSeq}"
    case HeadBehindChain(headLastSeq, chainEnd) =>
      s"HEAD covers seq $headLastSeq, short of seq $chainEnd"
    case HeadPastChain(head, chainEnd) =>
      s"HEAD covers seq ${head.lastSeq}, past seq $chainEnd, and holds events of its own"
    case HeadNotLowered(head, chainEnd, failure) =>
      s"HEAD covers seq ${head.lastSeq}, past seq $chainEnd, and lowering it failed: $failure"
    case HeadUnreadable(error) =>
      s"HEAD could not be read: ${Option(error.getMessage).getOrElse(error.getClass.getName)}"
    case Refused(failure) => failure.toString
    case OutOfTime(budget, lastFailure) =>
      s"S3 still failed when the $budget retry budget ran out: $lastFailure"

final class ShipStoppedException(
    uuid: String,
    firstSeq: Long,
    lastSeq: Long,
    outcome: SegmentCommit.NotCommitted | SegmentCommit.Unknown
) extends IllegalStateException(
      s"[ship] $uuid seq $firstSeq..$lastSeq ${ShipStoppedException.verdict(outcome)}",
      ShipStoppedException.stopOf(outcome).cause.orNull
    )

object ShipStoppedException:
  private def stopOf(outcome: SegmentCommit.NotCommitted | SegmentCommit.Unknown): ShipStop =
    outcome match
      case SegmentCommit.NotCommitted(stop) => stop
      case SegmentCommit.Unknown(stop) => stop

  private def verdict(outcome: SegmentCommit.NotCommitted | SegmentCommit.Unknown): String =
    outcome match
      case SegmentCommit.NotCommitted(stop) => s"did not commit: $stop"
      case SegmentCommit.Unknown(stop) => s"may have committed: $stop"

/** How one segment ship ended. */
enum SegmentCommit:
  case Committed(head: Head)

  case NotCommitted(stop: ShipStop)

  /** HEAD may cover the segment. */
  case Unknown(stop: ShipStop)

final class S3EventLogShipper(
    uuid: String,
    head: Ref[IO, Head],
    retryPolicy: IO[ShipRetryPolicy],
    s3log: S3EventLog,
    headCapacity: HeadCapacity = HeadCapacity.Default
) extends Shipper:
  import S3EventLogShipper.*

  def ship(firstSeq: Long, lastSeq: Long, events: List[Event]): IO[Unit] =
    commit(firstSeq, lastSeq, events).flatMap {
      case SegmentCommit.Committed(_) => IO.unit
      case stopped: (SegmentCommit.NotCommitted | SegmentCommit.Unknown) =>
        IO.raiseError(ShipStoppedException(uuid, firstSeq, lastSeq, stopped))
    }

  /** The CAS of HEAD is the only commit point. HEAD takes the events itself while they fit there
    * beside the recent ones; otherwise a segment takes them all first, and HEAD then covers it. A
    * failure S3 may recover from repeats the same ship until the retry policy's budget ends it.
    */
  def commit(firstSeq: Long, lastSeq: Long, events: List[Event]): IO[SegmentCommit] =
    retryPolicy
      .flatMap { retry =>
        headAtChainEnd(firstSeq - 1).flatMap {
          case Left(stop) => IO.pure(SegmentCommit.NotCommitted(stop))
          case Right(expected) =>
            val batch = Batch.of(expected, lastSeq, events, headCapacity)
            retry
              .retrying[Unsettled, SegmentCommit](s"[ship] $uuid seq $firstSeq..$lastSeq") {
                (previous, deadline) =>
                  val progress = previous.fold(Progress.Unsent)(_.progress)
                  attempt(expected, batch, progress, s3log.until(deadline))
                    .map(_.left.map(_.after(previous)))
              }
              .map(
                _.left
                  .map { unsettled =>
                    unsettled.progress.stopped(ShipStop.OutOfTime(retry.budget, unsettled.failure))
                  }
                  .merge
              )
        }
      }
      .flatTap {
        case SegmentCommit.Committed(advanced) => head.set(advanced)
        case _ => IO.unit
      }

  private def attempt(
      expected: Head,
      batch: Batch,
      progress: Progress,
      calls: ShipCalls
  ): IO[Either[Unsettled, SegmentCommit]] =
    (batch, progress) match
      case (Batch.InSegment(next, firstSeq, events), Progress.Unsent) =>
        calls.shipSegment(uuid, expected.epoch, firstSeq, next.lastSeq, events).flatMap {
          case Right(SegmentWrite.Stored) =>
            moveHead(expected, next, Progress.SegmentStored, calls)
          case Right(SegmentWrite.AlreadyStored) =>
            moveHead(expected, next, Progress.HeadMayCover, calls)
          case Left(failure) => IO.pure(progress.failed(failure))
        }
      case _ => moveHead(expected, batch.next, progress, calls)

  private def moveHead(
      expected: Head,
      next: HeadBody,
      progress: Progress,
      calls: ShipCalls
  ): IO[Either[Unsettled, SegmentCommit]] =
    calls.replaceHead(uuid, expected, next).flatMap {
      case Right(advanced) => IO.pure(Right(SegmentCommit.Committed(advanced)))
      case Left(S3Failure.DeadlinePassed) => IO.pure(progress.failed(S3Failure.DeadlinePassed))
      case Left(casFailure) =>
        // HEAD decides: an earlier write of ours may have moved it.
        calls.readHead(uuid).attempt.map {
          case Left(_) | Right(Left(_)) if casFailure.isRefusal => progress.failed(casFailure)
          case read => progress.settle(expected, next.lastSeq, casFailure, read)
        }
    }

  // A legacy HEAD ahead of the chain end is lowered before shipping.
  private def headAtChainEnd(chainEnd: Long): IO[Either[ShipStop, Head]] =
    head.get.flatMap { current =>
      if current.lastSeq == chainEnd then IO.pure(Right(current))
      else if current.lastSeq < chainEnd then
        IO.pure(Left(ShipStop.HeadBehindChain(current.lastSeq, chainEnd)))
      else if !current.recent.isEmpty then IO.pure(Left(ShipStop.HeadPastChain(current, chainEnd)))
      else
        s3log.lowerHead(uuid, current, chainEnd).flatMap {
          case Right(lowered) => head.set(lowered).as(Right(lowered))
          case Left(failure) => IO.pure(Left(ShipStop.HeadNotLowered(current, chainEnd, failure)))
        }
    }

object S3EventLogShipper:
  /** How a commit reaches S3, up to `next`, the HEAD that commits it. */
  private enum Batch(val next: HeadBody):
    case InHead(override val next: HeadBody) extends Batch(next)

    /** `events` start at the first one that no segment holds yet, not at the commit's own first. */
    case InSegment(override val next: HeadBody, firstSeq: Long, events: EventLines)
        extends Batch(next)

  private object Batch:
    def of(head: Head, lastSeq: Long, events: List[Event], capacity: HeadCapacity): Batch =
      require(
        head.lastSeq + events.size == lastSeq,
        s"${events.size} events after seq ${head.lastSeq} do not end at seq $lastSeq"
      )
      val added = EventLines.of(events)
      val inHead = HeadBody(head.epoch, head.segmentsEnd, head.recent ++ added)
      if capacity.fits(inHead, alone = HeadBody(head.epoch, head.segmentsEnd, added)) then
        InHead(inHead)
      else InSegment(HeadBody(head.epoch, lastSeq), head.segmentsEnd + 1, inHead.recent)

  private final case class Unsettled(failure: S3Failure, progress: Progress):
    def after(previous: Option[Unsettled]): Unsettled = (failure, previous) match
      case (S3Failure.DeadlinePassed, Some(earlier)) => copy(failure = earlier.failure)
      case _ => this

    override def toString: String = failure.toString

  private enum Progress:
    case Unsent, SegmentStored, HeadMayCover

    def stopped(stop: ShipStop): SegmentCommit = this match
      case Unsent | SegmentStored => SegmentCommit.NotCommitted(stop)
      case HeadMayCover => SegmentCommit.Unknown(stop)

    def failed(failure: S3Failure): Either[Unsettled, SegmentCommit] = failure match
      case refused: S3Failure.Rejected => Right(stopped(ShipStop.Refused(refused)))
      case retryable => Left(Unsettled(retryable, this))

    def settle(
        expected: Head,
        lastSeq: Long,
        casFailure: S3Failure,
        read: Either[Throwable, Either[S3Failure, Option[Head]]]
    ): Either[Unsettled, SegmentCommit] =
      read match
        case Left(error) => Right(SegmentCommit.Unknown(ShipStop.HeadUnreadable(error)))
        case Right(Left(S3Failure.DeadlinePassed)) => HeadMayCover.failed(casFailure)
        // A 412 or 409 may follow an earlier unanswered HEAD write of ours.
        case Right(Left(readFailure)) => HeadMayCover.failed(readFailure)
        case Right(Right(None)) => Right(SegmentCommit.NotCommitted(ShipStop.HeadMissing))
        case Right(Right(Some(found))) if found.epoch != expected.epoch =>
          val stop = ShipStop.HeadTakenOver(expected.epoch, found)
          Right(
            if found.lastSeq < lastSeq then SegmentCommit.NotCommitted(stop)
            else SegmentCommit.Unknown(stop)
          )
        case Right(Right(Some(found))) if found.lastSeq == lastSeq =>
          Right(SegmentCommit.Committed(found))
        case Right(Right(Some(found))) if found.etag == expected.etag =>
          (if casFailure.isInconclusive then HeadMayCover else this).failed(casFailure)
        case Right(Right(Some(found))) =>
          Right(SegmentCommit.Unknown(ShipStop.HeadMoved(expected, found)))
