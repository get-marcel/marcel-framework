package marcel.runtime.store

import cats.effect.{IO, Ref}

import scala.concurrent.duration.*

enum ShipStop:
  case HeadTakenOver(ourEpoch: Long, head: Head)

  case HeadMissing

  /** HEAD is on our epoch with a new ETag, but not at the batch's last seq. */
  case HeadMoved(expected: Head, found: Head)

  case HeadBehindChain(headLastSeq: Long, chainEnd: Long)

  case HeadNotLowered(head: Head, chainEnd: Long, failure: S3Failure)

  case HeadUnreadable(error: Throwable)

  case Refused(failure: S3Failure.Rejected)

  case OutOfTime(budget: FiniteDuration, lastFailure: S3Failure)

  def cause: Option[Throwable] = this match
    case HeadNotLowered(_, _, failure) => failure.cause
    case HeadUnreadable(error) => Some(error)
    case OutOfTime(_, lastFailure) => lastFailure.cause
    case HeadTakenOver(_, _) | HeadMissing | HeadMoved(_, _) | HeadBehindChain(_, _) | Refused(_) =>
      None

  override def toString: String = this match
    case HeadTakenOver(ourEpoch, head) =>
      s"HEAD belongs to epoch ${head.epoch} at seq ${head.lastSeq}; this writer holds $ourEpoch"
    case HeadMissing => "HEAD is missing"
    case HeadMoved(expected, found) =>
      s"HEAD moved to seq ${found.lastSeq} on epoch ${found.epoch}; expected seq ${expected.lastSeq}"
    case HeadBehindChain(headLastSeq, chainEnd) =>
      s"HEAD covers seq $headLastSeq, short of seq $chainEnd"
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
    outcome: CommitOutcome.NotCommitted | CommitOutcome.Unknown
) extends IllegalStateException(
      s"[ship] $uuid seq $firstSeq..$lastSeq ${ShipStoppedException.verdict(outcome)}",
      ShipStoppedException.stopOf(outcome).cause.orNull
    )

object ShipStoppedException:
  private def stopOf(outcome: CommitOutcome.NotCommitted | CommitOutcome.Unknown): ShipStop =
    outcome match
      case CommitOutcome.NotCommitted(stop) => stop
      case CommitOutcome.Unknown(stop) => stop

  private def verdict(outcome: CommitOutcome.NotCommitted | CommitOutcome.Unknown): String =
    outcome match
      case CommitOutcome.NotCommitted(stop) => s"did not commit: $stop"
      case CommitOutcome.Unknown(stop) => s"may have committed: $stop"

/** How one commit to the log in S3 ended. */
enum CommitOutcome:
  case Committed(head: Head)

  case NotCommitted(stop: ShipStop)

  /** The log may hold the events. */
  case Unknown(stop: ShipStop)

final class S3EventLogShipper(
    uuid: String,
    head: Ref[IO, Head],
    retryPolicy: IO[ShipRetryPolicy],
    s3log: S3EventLog,
    headCapacity: HeadCapacity = HeadCapacity.Default
) extends Shipper:
  import S3EventLogShipper.*

  // The ETag of the HEAD that a write of ours may still replace.
  private val unsettledEtag = Ref.unsafe[IO, Option[String]](None)

  def ship(logged: LoggedEvents): IO[Unit] =
    commit(logged).flatMap {
      case CommitOutcome.Committed(_) => IO.unit
      case stopped: (CommitOutcome.NotCommitted | CommitOutcome.Unknown) =>
        IO.raiseError(ShipStoppedException(uuid, logged.firstSeq, logged.lastSeq, stopped))
    }

  /** Adds `logged` to the log, or none of it, and repeats while S3 may recover until the retry
    * policy's budget ends. After `Unknown`, committing the same events again can settle it.
    */
  def commit(logged: LoggedEvents): IO[CommitOutcome] =
    headAtChainEnd(logged.firstSeq - 1).flatMap {
      case Left(stop) => IO.pure(CommitOutcome.NotCommitted(stop))
      case Right(expected) =>
        for
          retry <- retryPolicy
          leftUnsettled <- unsettledEtag.getAndSet(Some(expected.etag))
          outcome <- commitFrom(
            expected,
            logged,
            Progress(isSegmentStored = false, canHeadCover = leftUnsettled.contains(expected.etag)),
            retry
          )
          _ <- outcome match
            case CommitOutcome.Committed(advanced) => head.set(advanced)
            case CommitOutcome.NotCommitted(_) => unsettledEtag.set(None)
            case CommitOutcome.Unknown(_) => IO.unit
        yield outcome
    }

  private def commitFrom(
      expected: Head,
      logged: LoggedEvents,
      initial: Progress,
      retry: ShipRetryPolicy
  ): IO[CommitOutcome] =
    val plan = CommitPlan.of(expected.body, EventLines.of(logged.events.toList), headCapacity)
    retry
      .retrying[Unsettled, CommitOutcome](
        s"[ship] $uuid seq ${logged.firstSeq}..${logged.lastSeq}"
      ) { (previous, deadline) =>
        val progress = previous.fold(initial)(_.progress)
        attempt(expected, plan, progress, s3log.until(deadline))
          .map(_.left.map(_.after(previous)))
      }
      .map(
        _.left
          .map { unsettled =>
            unsettled.progress.stopped(ShipStop.OutOfTime(retry.budget, unsettled.failure))
          }
          .merge
      )

  private def attempt(
      expected: Head,
      plan: CommitPlan,
      progress: Progress,
      calls: ShipCalls
  ): IO[Either[Unsettled, CommitOutcome]] =
    plan match
      case CommitPlan.InSegment(next, firstSeq, events) if !progress.isSegmentStored =>
        calls.shipSegment(uuid, expected.epoch, firstSeq, next.lastSeq, events).flatMap {
          case Right(SegmentWrite.Stored) =>
            moveHead(expected, next, progress.copy(isSegmentStored = true), calls)
          case Right(SegmentWrite.AlreadyStored) =>
            moveHead(expected, next, Progress(isSegmentStored = true, canHeadCover = true), calls)
          case Left(failure) => IO.pure(progress.failed(failure))
        }
      case CommitPlan.InSegment(next, _, _) => moveHead(expected, next, progress, calls)
      case CommitPlan.InHead(next) => moveHead(expected, next, progress, calls)

  private def moveHead(
      expected: Head,
      next: HeadBody,
      progress: Progress,
      calls: ShipCalls
  ): IO[Either[Unsettled, CommitOutcome]] =
    calls.replaceHead(uuid, expected, next).flatMap {
      case Right(advanced) => IO.pure(Right(CommitOutcome.Committed(advanced)))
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
      else
        s3log.lowerHead(uuid, current, chainEnd).flatMap {
          case Right(lowered) => head.set(lowered).as(Right(lowered))
          case Left(failure) => IO.pure(Left(ShipStop.HeadNotLowered(current, chainEnd, failure)))
        }
    }

object S3EventLogShipper:
  /** The writes of a commit; HEAD becomes `next` in the last one. */
  private enum CommitPlan:
    case InHead(next: HeadBody)

    /** `events` start with the recent ones of HEAD, before the commit's own. */
    case InSegment(next: HeadBody, firstSeq: Long, events: EventLines)

  private object CommitPlan:
    def of(head: HeadBody, added: EventLines, capacity: HeadCapacity): CommitPlan =
      val inHead = head.withRecent(added)
      if capacity.fits(inHead) then InHead(inHead)
      else InSegment(inHead.inSegments, head.segmentsEnd + 1, inHead.recent)

  private final case class Unsettled(failure: S3Failure, progress: Progress):
    def after(previous: Option[Unsettled]): Unsettled = (failure, previous) match
      case (S3Failure.DeadlinePassed, Some(earlier)) => copy(failure = earlier.failure)
      case _ => this

    override def toString: String = failure.toString

  /** `canHeadCover` once a HEAD write of ours may have landed or may still land. */
  private final case class Progress(isSegmentStored: Boolean, canHeadCover: Boolean):
    def stopped(stop: ShipStop): CommitOutcome =
      if canHeadCover then CommitOutcome.Unknown(stop) else CommitOutcome.NotCommitted(stop)

    def failed(failure: S3Failure): Either[Unsettled, CommitOutcome] = failure match
      case refused: S3Failure.Rejected => Right(stopped(ShipStop.Refused(refused)))
      case retryable => Left(Unsettled(retryable, this))

    def settle(
        expected: Head,
        lastSeq: Long,
        casFailure: S3Failure,
        read: Either[Throwable, Either[S3Failure, Option[Head]]]
    ): Either[Unsettled, CommitOutcome] =
      val unsettled = copy(canHeadCover = true)
      read match
        case Left(error) => Right(CommitOutcome.Unknown(ShipStop.HeadUnreadable(error)))
        case Right(Left(S3Failure.DeadlinePassed)) => unsettled.failed(casFailure)
        // A 412 or 409 may follow an earlier unanswered HEAD write of ours.
        case Right(Left(readFailure)) => unsettled.failed(readFailure)
        case Right(Right(None)) => Right(CommitOutcome.NotCommitted(ShipStop.HeadMissing))
        case Right(Right(Some(found))) if found.epoch != expected.epoch =>
          val stop = ShipStop.HeadTakenOver(expected.epoch, found)
          Right(
            if found.lastSeq < lastSeq then CommitOutcome.NotCommitted(stop)
            else CommitOutcome.Unknown(stop)
          )
        case Right(Right(Some(found))) if found.lastSeq == lastSeq =>
          Right(CommitOutcome.Committed(found))
        case Right(Right(Some(found))) if found.etag == expected.etag =>
          (if casFailure.isInconclusive then unsettled else this).failed(casFailure)
        case Right(Right(Some(found))) =>
          Right(CommitOutcome.Unknown(ShipStop.HeadMoved(expected, found)))
