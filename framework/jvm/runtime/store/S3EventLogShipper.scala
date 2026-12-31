package marcel.runtime.store

import cats.effect.{Deferred, IO, Ref}
import cats.syntax.all.*
import marcel.core.Event

import scala.concurrent.duration.*

enum ShipStop:
  case RecentNotFlushed(error: Throwable)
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
    case RecentNotFlushed(error) => Some(error)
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
    case RecentNotFlushed(error) => s"the recent events could not be stored: $error"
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
    limits: S3EventLogShipper.RecentLimits = S3EventLogShipper.RecentLimits.Default,
    flush: Ref[IO, Option[S3EventLogShipper.Flush]] = Ref.unsafe(None)
) extends Shipper:
  import S3EventLogShipper.*

  def ship(firstSeq: Long, lastSeq: Long, events: List[Event]): IO[Unit] =
    commit(firstSeq, lastSeq, events).flatMap {
      case SegmentCommit.Committed(_) => IO.unit
      case stopped: (SegmentCommit.NotCommitted | SegmentCommit.Unknown) =>
        IO.raiseError(ShipStoppedException(uuid, firstSeq, lastSeq, stopped))
    }

  /** The CAS of HEAD over the segment is the only commit point. A failure S3 may recover from
    * repeats the same ship until the retry policy's budget ends it.
    */
  def commit(firstSeq: Long, lastSeq: Long, events: List[Event]): IO[SegmentCommit] =
    retryPolicy
      .flatMap { retry =>
        headAtChainEnd(firstSeq - 1).flatMap {
          case Left(stop) => IO.pure(SegmentCommit.NotCommitted(stop))
          case Right(expected) =>
            recentToKeep(expected, events).attempt.flatMap {
              // Nothing was sent for these events, so they are certainly not committed.
              case Left(error) =>
                IO.pure(SegmentCommit.NotCommitted(ShipStop.RecentNotFlushed(error)))
              case Right(kept) =>
                val isInline = events.nonEmpty && bytesOf(events) <= limits.inlineBytes
                val next =
                  HeadBody(expected.epoch, lastSeq, if isInline then kept ++ events else Nil)
                retry
                  .retrying[Unsettled, SegmentCommit](s"[ship] $uuid seq $firstSeq..$lastSeq") {
                    (previous, deadline) =>
                      val progress = previous.fold(Progress.Unsent)(_.progress)
                      attempt(
                        expected,
                        next,
                        isInline,
                        firstSeq,
                        events,
                        progress,
                        s3log.until(deadline)
                      )
                        .map(_.left.map(_.after(previous)))
                  }
                  .map(
                    _.left
                      .map { unsettled =>
                        unsettled.progress
                          .stopped(ShipStop.OutOfTime(retry.budget, unsettled.failure))
                      }
                      .merge
                  )
            }
        }
      }
      .flatTap {
        case SegmentCommit.Committed(advanced) => head.set(advanced) *> flushIfLarge(advanced)
        case _ => IO.unit
      }

  /** Starts to store the recent events as a segment; HEAD keeps them until that is confirmed. */
  private def flushIfLarge(current: Head): IO[Unit] =
    flush.get.flatMap { running =>
      IO.whenA(running.isEmpty && isLarge(current.recent))(startFlush(current).void)
    }

  private def isLarge(recent: List[Event]): Boolean =
    recent.sizeIs >= limits.flushEvents || bytesOf(recent) >= limits.flushBytes

  private def startFlush(current: Head): IO[Flush] =
    val first = current.segmentsEnd + 1
    val store = retryPolicy.flatMap(
      _.retrying[S3Failure, Unit](s"[ship] $uuid flush seq $first..${current.lastSeq}")(
        (_, deadline) =>
          s3log
            .until(deadline)
            .shipSegment(uuid, current.epoch, first, current.lastSeq, current.recent)
            .map(_.void)
      )
    )
    Deferred[IO, Boolean].flatMap { isStored =>
      val started = Flush(current.lastSeq, isStored)
      store.attempt
        .map(_.exists(_.isRight))
        .flatMap(isStored.complete)
        .start *> flush.set(Some(started)).as(started)
    }

  /** The seq up to which segments are known to hold the log; waits for it if `mustWait`. */
  private def flushedThrough(current: Head, mustWait: Boolean): IO[Long] =
    flush.get.flatMap {
      case Some(Flush(lastSeq, isStored)) =>
        (if mustWait then isStored.get.map(Some(_)) else isStored.tryGet).flatMap {
          case Some(true) => flush.set(None).as(math.max(lastSeq, current.segmentsEnd))
          case Some(false) => flush.set(None).as(current.segmentsEnd)
          case None => IO.pure(current.segmentsEnd)
        }
      case None => IO.pure(current.segmentsEnd)
    }

  /** The recent events that HEAD must still hold, after a complete flush if there is no room. */
  private def recentToKeep(current: Head, events: List[Event]): IO[List[Event]] =
    def keptAfter(seq: Long) = current.recent.drop((seq - current.segmentsEnd).toInt)
    def hasRoom(kept: List[Event]) =
      bytesOf(events) <= limits.inlineBytes && bytesOf(kept) + bytesOf(events) <= limits.maxBytes
    def flushAll(from: Head): IO[List[Event]] =
      flushedThrough(from, mustWait = true).flatMap { through =>
        val kept = keptAfter(through)
        if kept.isEmpty || hasRoom(kept) then IO.pure(kept)
        else
          startFlush(from.copy(recent = kept)) *> flushedThrough(from, mustWait = true).flatMap {
            case done if done == from.lastSeq => IO.pure(Nil)
            case _ => IO.raiseError(IllegalStateException(s"[ship] $uuid could not flush"))
          }
      }
    if events.isEmpty then IO.pure(current.recent)
    else
      flushedThrough(current, mustWait = false).map(keptAfter).flatMap { kept =>
        if hasRoom(kept) then IO.pure(kept) else flushAll(current)
      }

  private def bytesOf(events: List[Event]): Long =
    cats.data.NonEmptyList.fromList(events).fold(0L)(S3EventLog.segmentBytes)

  private def attempt(
      expected: Head,
      next: HeadBody,
      isInline: Boolean,
      firstSeq: Long,
      events: List[Event],
      progress: Progress,
      calls: ShipCalls
  ): IO[Either[Unsettled, SegmentCommit]] =
    progress match
      case _ if isInline => moveHead(expected, next, progress, calls)
      case Progress.Unsent =>
        calls.shipSegment(uuid, expected.epoch, firstSeq, next.lastSeq, events).flatMap {
          case Right(SegmentWrite.Stored) =>
            moveHead(expected, next, Progress.SegmentStored, calls)
          case Right(SegmentWrite.AlreadyStored) =>
            moveHead(expected, next, Progress.HeadMayCover, calls)
          case Left(failure) => IO.pure(progress.failed(failure))
        }
      case Progress.SegmentStored | Progress.HeadMayCover =>
        moveHead(expected, next, progress, calls)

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
      else
        s3log.lowerHead(uuid, current, chainEnd).flatMap {
          case Right(lowered) => head.set(lowered).as(Right(lowered))
          case Left(failure) => IO.pure(Left(ShipStop.HeadNotLowered(current, chainEnd, failure)))
        }
    }

object S3EventLogShipper:
  final case class Flush(lastSeq: Long, isStored: Deferred[IO, Boolean])

  /** What HEAD may hold: past `flush*`, a flush starts; past `maxBytes`, a commit waits for it. */
  final case class RecentLimits(
      inlineBytes: Long,
      flushEvents: Int,
      flushBytes: Long,
      maxBytes: Long
  )

  object RecentLimits:
    val Default: RecentLimits = RecentLimits(
      java.nio.file.Files.readString(java.nio.file.Path.of("/tmp/w/inline.cfg")).trim.toLong,
      64,
      32L * 1024,
      128L * 1024
    )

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
