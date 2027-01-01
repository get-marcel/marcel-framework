package marcel.jobs

import java.time.Instant
import java.util.concurrent.atomic.AtomicReference

import scala.math.Ordering.Implicits.infixOrderingOps

import cats.effect.std.Mutex
import cats.effect.{IO, Ref as CatsRef}
import marcel.async.*
import marcel.codec.*
import marcel.core.*
import marcel.read.*
import marcel.runtime.*

/** `GuardLost` means the append's condition failed before anything was written. */
private[marcel] enum GuardedAppend[+U, +B]:
  case Appended(prepared: B)
  case Rejected(prepared: B, rejection: CommandRejectedError)
  case NotPrepared(reason: U)
  case GuardLost

private[marcel] case object ReadConflict

/** A claimed tracked-job attempt and the lease this worker renews for it. Each append commits only
  * while this worker still owns the attempt under that lease; appends and renewals never overlap.
  */
private[marcel] final class OwnedJobAttempt(
    val job: TrackedJob,
    val attemptNumber: Int,
    val attemptedAt: Instant,
    workerId: String,
    lease: CatsRef[IO, Instant],
    lifecycleMutex: Mutex[IO],
    append: InternalAppend,
    resyncIndex: IO[Unit]
):
  private val causation = Some(CausationId(job.id.value))

  def carrierAttempt: CarrierAttempt = CarrierAttempt(job.id, attemptNumber)

  def currentJob(raw: RawDb): Option[TrackedJob] = Carrier.jobRow(raw, job.id)

  /** Extends the lease while the attempt is still owned. False once ownership is lost, and always
    * while the lease is `EpochMillis.Latest`.
    */
  def renew(leaseFrom: Instant => Instant): IO[Boolean] = lifecycleMutex.lock.surround {
    for
      previousLeaseUntil <- lease.get
      renewedAt = new AtomicReference(Instant.EPOCH)
      nextLeaseUntil = new AtomicReference(Instant.EPOCH)
      renewalCondition = (raw: RawDb, lockedNow: Instant) =>
        IO {
          val owns = lockedNow < previousLeaseUntil && isOwnedUnder(previousLeaseUntil)(raw)
          if owns then
            renewedAt.set(lockedNow)
            nextLeaseUntil.set(previousLeaseUntil.plusMillis(1L) max leaseFrom(lockedNow))
          owns
        }
      renewed <-
        if previousLeaseUntil == EpochMillis.Latest then IO.pure(false)
        else
          append
            .lifecycleWhen(
              condition = renewalCondition,
              drafts = Nil,
              causation = causation,
              principal = JobPrincipal.unprivilegedSystem,
              builders = List(env =>
                Event.JobLeaseRenewed(
                  eventEnvelope = env,
                  trackedJobId = job.id,
                  attemptNumber = attemptNumber,
                  workerId = workerId,
                  previousLeaseUntil = previousLeaseUntil,
                  renewedAt = renewedAt.get(),
                  leaseUntil = nextLeaseUntil.get()
                )
              )
            )
            .flatTap {
              case true => lease.set(nextLeaseUntil.get())
              case false =>
                MarcelLog.line(
                  None,
                  s"job lease renewal fence lost: job=${job.id.value} " +
                    s"attempt=$attemptNumber worker=$workerId leaseUntil=$previousLeaseUntil"
                ) *> resyncIndex
            }
    yield renewed
  }

  /** Appends what `prepare` returns while this worker owns the attempt and `stillHolds`;
    * `GuardLost` otherwise. `prepare` runs under the writer lock and the lifecycle mutex, receives
    * the lease it is checked against, and must not append.
    */
  def appendOwned[U, B](
      prepare: (TypedDb[Any], Instant) => IO[Either[U, (List[EventDraft], B)]],
      principal: JobPrincipal,
      stillHolds: RawDb => Boolean = _ => true
  ): IO[GuardedAppend[U, B]] =
    lifecycleMutex.lock.surround {
      lease.get.flatMap { expectedLeaseUntil =>
        append
          .when[GuardedAppend[U, Nothing], B](
            (db, lockedNow) =>
              val isOwned =
                lockedNow < expectedLeaseUntil && isOwnedUnder(expectedLeaseUntil)(db.rawDb)
              if !(isOwned && stillHolds(db.rawDb)) then IO.pure(Left(GuardedAppend.GuardLost))
              else prepare(db, expectedLeaseUntil).map(_.left.map(GuardedAppend.NotPrepared(_)))
            ,
            causation,
            principal
          )
          .flatMap {
            case Left(GuardedAppend.GuardLost) =>
              logDropped("stale job outcome dropped", Some(expectedLeaseUntil))
                .as(GuardedAppend.GuardLost)
            case Left(notAppended) => IO.pure(notAppended)
            case Right(PreparedAppend(prepared, Right(_))) =>
              IO.pure(GuardedAppend.Appended(prepared))
            case Right(PreparedAppend(prepared, Left(rejected))) =>
              IO.pure(GuardedAppend.Rejected(prepared, rejected))
          }
      }
    }

  /** Like [[appendOwned]], and only while `fence` still matches current state. When the fence read
    * the whole database without reading `trackedJob` explicitly, this attempt's own lease renewal
    * does not count as a change.
    */
  def appendFenced[B](
      drafts: List[EventDraft],
      prepared: B,
      principal: JobPrincipal,
      fence: TrackingDb,
      stillHolds: RawDb => Boolean = _ => true
  ): IO[GuardedAppend[ReadConflict.type, B]] =
    appendOwned[ReadConflict.type, B](
      (db, expectedLeaseUntil) =>
        IO.pure(
          Either.cond(
            !isStale(fence, expectedLeaseUntil)(db.rawDb),
            drafts -> prepared,
            ReadConflict
          )
        ),
      principal,
      stillHolds
    ).flatTap {
      case GuardedAppend.NotPrepared(ReadConflict) => logDropped("job read-set conflict", None)
      case _ => IO.unit
    }

  def isFenceCurrent(fence: TrackingDb, expectedLeaseUntil: Instant)(raw: RawDb): Boolean =
    !isStale(fence, expectedLeaseUntil)(raw)

  /** Framework-only batches raise on rejection; false means ownership is lost. */
  def appendLifecycle(drafts: List[EventDraft], principal: JobPrincipal): IO[Boolean] =
    appendOwned[Nothing, Unit]((_, _) => IO.pure(Right(drafts -> ())), principal).flatMap {
      case GuardedAppend.Appended(_) => IO.pure(true)
      case GuardedAppend.GuardLost => IO.pure(false)
      case GuardedAppend.Rejected(_, rejected) => IO.raiseError(rejected)
      case GuardedAppend.NotPrepared(never) => never
    }

  /** Whether `raw` shows this worker owning the attempt under a lease that outlasts `now`. */
  def holdsLease(raw: RawDb, now: Instant): Boolean =
    currentJob(raw).map(_.status) match
      case Some(JobStatus.Attempting(_, Some(leaseUntil))) =>
        now < leaseUntil && isOwnedUnder(leaseUntil)(raw)
      case _ => false

  private def isOwnedUnder(expectedLeaseUntil: Instant)(raw: RawDb): Boolean =
    currentJob(raw).exists { current =>
      current.status == JobStatus.Attempting(Some(workerId), Some(expectedLeaseUntil)) &&
      current.attempts.lastOption.exists(attempt =>
        attempt.attemptNumber == attemptNumber &&
          attempt.workerId.contains(workerId) &&
          attempt.leaseUntil.contains(expectedLeaseUntil) &&
          attempt.outcome.isEmpty
      )
    }

  private def isStale(fence: TrackingDb, expectedLeaseUntil: Instant)(raw: RawDb): Boolean =
    if fence.sawWholeDb then
      fence.isStaleAgainst(
        raw,
        asyncReadEquivalent(
          expectedLeaseUntil,
          allowOwnHeartbeat = !fence.explicitlyRead(EntityName("trackedJob"))
        )
      )
    else fence.isStaleAgainst(raw)

  private def asyncReadEquivalent(expectedLeaseUntil: Instant, allowOwnHeartbeat: Boolean)(
      entity: EntityName,
      before: Option[Map[Ref, EntityInstance]],
      current: Option[Map[Ref, EntityInstance]]
  ): Boolean =
    def sameRows: Boolean = (before, current) match
      case (Some(left), Some(right)) => left eq right
      case (None, None) => true
      case _ => false

    if entity != EntityName("trackedJob") || !allowOwnHeartbeat then sameRows
    else
      (before, current) match
        case (Some(left), Some(right)) =>
          val ownRef = job.id.toRef
          val isOwnRowEquivalent = (left.get(ownRef), right.get(ownRef)) match
            case (Some(beforeRow), Some(currentRow)) =>
              ownHeartbeatEquivalent(beforeRow, currentRow, expectedLeaseUntil)
            case (None, None) => true
            case _ => false
          isOwnRowEquivalent && EntityRows.differing(left, right).forall(_ == ownRef)
        case (None, None) => true
        case _ => false

  private def ownHeartbeatEquivalent(
      beforeRow: EntityInstance,
      currentRow: EntityInstance,
      expectedLeaseUntil: Instant
  ): Boolean =
    (for
      before <- TrackedJobCodec.decodeFromMap(beforeRow).toOption
      current <- TrackedJobCodec.decodeFromMap(currentRow).toOption
      beforeAttempt <- before.attempts.lastOption
      currentAttempt <- current.attempts.lastOption
    yield
      val currentOwnership = current.status match
        case JobStatus.Attempting(Some(`workerId`), Some(`expectedLeaseUntil`)) => true
        case _ => false
      val beforeOwnership = before.status match
        case JobStatus.Attempting(Some(`workerId`), Some(leaseUntil)) =>
          leaseUntil <= expectedLeaseUntil
        case _ => false
      val normalizedBefore = before.copy(
        updatedAt = current.updatedAt,
        status = current.status,
        attempts = before.attempts.dropRight(1) :+ beforeAttempt.copy(
          leaseUntil = currentAttempt.leaseUntil
        )
      )
      currentOwnership && beforeOwnership && beforeAttempt.outcome.isEmpty &&
      currentAttempt.outcome.isEmpty && beforeAttempt.attemptNumber == attemptNumber &&
      currentAttempt.attemptNumber == attemptNumber && normalizedBefore == current
    ).contains(true)

  private def logDropped(reason: String, leaseUntil: Option[Instant]): IO[Unit] =
    MarcelLog.line(
      None,
      s"$reason: job=${job.id.value} attempt=$attemptNumber worker=$workerId" +
        leaseUntil.fold("")(until => s" leaseUntil=$until")
    ) *> resyncIndex
