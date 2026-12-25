package marcel.jobs

import marcel.async.{JobDataMode, PersistedAsyncDataMode, PreparedCodec, PreparedPayloadMigration}
import marcel.core.{EventDraft, Ref}

import java.time.Instant

import io.circe.{Decoder, Encoder}
import scala.concurrent.duration.FiniteDuration

/** Marker trait for app-defined durable jobs. A job is operationally the same queue substrate used
  * by effects, delayed emission, and cron; this trait gives apps a typed public API so they don't
  * construct raw JSON/jobType strings by hand.
  */
trait JobRequested

final class JobRequestedMeta[J <: JobRequested](
    val jobType: String,
    val dataMode: JobDataMode,
    private[marcel] val preparedCodec: Option[PreparedCodec],
    val extractContext: J => List[Ref],
    val encoder: Encoder[J],
    val decoder: Decoder[J]
):
  private[marcel] val persistedDataMode: PersistedAsyncDataMode = dataMode match
    case JobDataMode.CapturedAtRequest => PersistedAsyncDataMode.CapturedAtRequest
    case JobDataMode.MaterializeOnceAtExecution =>
      val prepared = preparedCodec.getOrElse(
        throw new IllegalArgumentException(
          s"materialized job '$jobType' is missing its prepared codec"
        )
      )
      PersistedAsyncDataMode.MaterializeOnceAtExecution(
        prepared.version,
        prepared.schemaFingerprint
      )
    case JobDataMode.LatestAtEachAttempt => PersistedAsyncDataMode.LatestAtEachAttempt

  private[marcel] def acceptsPersistedDataMode(mode: PersistedAsyncDataMode): Boolean =
    (dataMode, mode) match
      case (JobDataMode.CapturedAtRequest, PersistedAsyncDataMode.CapturedAtRequest) => true
      case (
            JobDataMode.MaterializeOnceAtExecution,
            PersistedAsyncDataMode.MaterializeOnceAtExecution(version, fingerprint)
          ) =>
        preparedCodec.exists(_.canRead(version, fingerprint))
      case (JobDataMode.LatestAtEachAttempt, PersistedAsyncDataMode.LatestAtEachAttempt) => true
      case _ => false

object JobRequested:

  inline def captured[J <: JobRequested]: JobRequestedMeta[J] =
    ${ JobRequestedMacro.deriveCapturedImpl[J] }

  inline def materialized[J <: JobRequested, Prepared](
      preparedVersion: Int = 1,
      migrations: List[PreparedPayloadMigration] = Nil
  ): JobRequestedMeta[J] =
    ${ JobRequestedMacro.deriveMaterializedImpl[J, Prepared]('preparedVersion, 'migrations) }

  inline def latest[J <: JobRequested]: JobRequestedMeta[J] =
    ${ JobRequestedMacro.deriveLatestImpl[J] }

  def apply[J <: JobRequested](
      job: J,
      runAt: Instant = Instant.EPOCH,
      groupKey: String = "",
      priority: Int = 0
  )(using meta: JobRequestedMeta[J]): EventDraft =
    toDraft(job, runAt, groupKey, priority)

  def runNow[J <: JobRequested](
      job: J,
      groupKey: String = "",
      priority: Int = 0
  )(using meta: JobRequestedMeta[J]): EventDraft =
    toDraft(job, runAt = Instant.EPOCH, groupKey, priority)

  def runAt[J <: JobRequested](
      job: J,
      runAt: Instant,
      groupKey: String = "",
      priority: Int = 0
  )(using meta: JobRequestedMeta[J]): EventDraft =
    toDraft(job, runAt, groupKey, priority)

  def runAfter[J <: JobRequested](
      job: J,
      delay: FiniteDuration,
      groupKey: String = "",
      priority: Int = 0
  )(using meta: JobRequestedMeta[J]): EventDraft =
    EventDraft.DelayedEmissionAfter(List(runNow(job, groupKey, priority)), delay.toMillis)

  def toDraft[J <: JobRequested](
      job: J,
      runAt: Instant,
      groupKey: String = "",
      priority: Int = 0
  )(using meta: JobRequestedMeta[J]): EventDraft =
    EventDraft.JobRequested(
      jobType = meta.jobType,
      payload = meta.encoder(job),
      context = meta.extractContext(job),
      runAt = runAt,
      groupKey = groupKey,
      priority = priority,
      dataMode = meta.persistedDataMode
    )

  given conv[J <: JobRequested](using meta: JobRequestedMeta[J]): Conversion[J, EventDraft] =
    job => runNow(job)
