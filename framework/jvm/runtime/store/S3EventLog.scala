package marcel.runtime.store

import marcel.runtime.*

import cats.data.NonEmptyList
import cats.effect.{IO, Ref, Resource}
import cats.effect.syntax.all.*
import cats.syntax.all.*
import fs2.Stream
import io.circe.{Codec, Decoder, Encoder}
import io.circe.parser.decode
import io.circe.syntax.*
import marcel.core.*
import marcel.server.*
import marcel.codec.Codecs.given
import software.amazon.awssdk.auth.credentials.{
  AwsBasicCredentials,
  AwsCredentialsProvider,
  DefaultCredentialsProvider,
  StaticCredentialsProvider
}
import software.amazon.awssdk.awscore.exception.AwsServiceException
import software.amazon.awssdk.awscore.retry.AwsRetryStrategy
import software.amazon.awssdk.core.client.config.ClientOverrideConfiguration
import software.amazon.awssdk.http.urlconnection.UrlConnectionHttpClient
import software.amazon.awssdk.regions.Region
import software.amazon.awssdk.services.s3.S3Client

import scala.annotation.tailrec
import scala.collection.immutable.TreeSet
import scala.concurrent.duration.*
import scala.jdk.DurationConverters.*
import scala.util.Using

// HEAD alone says what the log is; readers cut segments at its `segmentsEnd`.

enum S3Failure:
  /** No answer settles the request: it may have been applied. */
  case Inconclusive(error: Throwable)

  /** 412 to a conditional request. */
  case PreconditionFailed

  /** 409 to a conditional request: another conditional write to the key was in progress. */
  case Conflict

  /** A claim under `claimedEpoch` found HEAD owned by a later epoch, and sent no write. */
  case HeadOwnedByLaterEpoch(claimedEpoch: Long, head: Head)

  /** Lowering `head` would lose the events only it holds, so no write was sent. */
  case HeadHoldsEvents(head: Head)

  /** The app has the event segment `segmentKey`, but no HEAD at `headKey`. */
  case SegmentsWithoutHead(headKey: String, segmentKey: String)

  case Rejected(statusCode: Int, errorCode: String)

  /** The retry deadline left no time to send the request. */
  case DeadlinePassed

  def cause: Option[Throwable] = this match
    case Inconclusive(error) => Some(error)
    case PreconditionFailed | Conflict | HeadOwnedByLaterEpoch(_, _) | HeadHoldsEvents(_) |
        SegmentsWithoutHead(_, _) | Rejected(_, _) | DeadlinePassed =>
      None

  def isInconclusive: Boolean = this match
    case Inconclusive(_) => true
    case PreconditionFailed | Conflict | HeadOwnedByLaterEpoch(_, _) | HeadHoldsEvents(_) |
        SegmentsWithoutHead(_, _) | Rejected(_, _) | DeadlinePassed =>
      false

  def isConditionLost: Boolean = this match
    case PreconditionFailed | Conflict | HeadOwnedByLaterEpoch(_, _) => true
    case Inconclusive(_) | HeadHoldsEvents(_) | SegmentsWithoutHead(_, _) | Rejected(_, _) |
        DeadlinePassed =>
      false

  def isRefusal: Boolean = this match
    case Rejected(_, _) => true
    case Inconclusive(_) | PreconditionFailed | Conflict | HeadOwnedByLaterEpoch(_, _) |
        HeadHoldsEvents(_) | SegmentsWithoutHead(_, _) | DeadlinePassed =>
      false

  def raised(operation: String): IllegalStateException =
    IllegalStateException(s"$operation failed: $this", cause.orNull)

  override def toString: String = this match
    case Inconclusive(error) =>
      s"S3 call inconclusive: ${Option(error.getMessage).getOrElse(error.getClass.getName)}"
    case PreconditionFailed => "S3 precondition failed (412)"
    case Conflict => "S3 conditional-write conflict (409)"
    case HeadOwnedByLaterEpoch(claimedEpoch, head) =>
      s"HEAD belongs to epoch ${head.epoch} at seq ${head.lastSeq}, later than epoch $claimedEpoch"
    case HeadHoldsEvents(head) =>
      s"HEAD alone holds the events from seq ${head.segmentsEnd + 1} to ${head.lastSeq}"
    case SegmentsWithoutHead(headKey, segmentKey) =>
      s"the object $headKey is missing from S3, but events of this app are still there, such as " +
        s"$segmentKey. Put back the last version of $headKey that the app wrote: with an older " +
        "one, the app loses the events written after it. Do not delete the app's other objects: " +
        "they hold its events"
    case Rejected(statusCode, errorCode) => s"S3 rejected the request ($statusCode $errorCode)"
    case DeadlinePassed => "S3 request not sent: the retry deadline passed"

object S3Failure:
  def of(error: Throwable, isConditional: Boolean): S3Failure =
    error match
      case service: AwsServiceException =>
        (service.statusCode(), errorCode(service)) match
          case (412, _) if isConditional => PreconditionFailed
          case (409, _) if isConditional => Conflict
          case (status, code) if status >= 400 && status < 500 && !isTransient(service) =>
            Rejected(status, code.getOrElse("unknown"))
          case _ => Inconclusive(service)
      case other => Inconclusive(other)

  def orRaise[A](operation: String)(result: Either[S3Failure, A]): IO[A] =
    IO.fromEither(result.left.map(_.raised(operation)))

  private def errorCode(service: AwsServiceException): Option[String] =
    Option(service.awsErrorDetails()).flatMap(details => Option(details.errorCode()))

  // Keep these codes aligned with the SDK's retryable service errors.
  private val TransientErrorCodes =
    Set("PriorRequestNotComplete", "RequestTimeout", "RequestTimeoutException", "InternalError")

  private def isTransient(service: AwsServiceException): Boolean =
    service.isThrottlingException || service.isClockSkewException || service.statusCode() == 408 ||
      errorCode(service).exists(TransientErrorCodes)

enum Precondition:
  case Always

  case IfAbsent

  case IfMatch(etag: String)

/** One S3 bucket. `list` and `deleteAll` raise on any S3 failure. */
trait S3Ops:
  def put(key: String, bytes: Array[Byte], pre: Precondition): IO[Either[S3Failure, String]]

  /** `Right(None)` when S3 answers that the key does not exist. */
  def get(key: String): IO[Either[S3Failure, Option[(Array[Byte], String)]]]

  def list(prefix: String): IO[List[String]]

  def deleteAll(keys: List[String]): IO[Unit]

  def location: IO[Either[S3Failure, BucketLocation]]

  /** This bucket with each `put`, `get` and `location` sent only while `deadline` leaves usable
    * time, with the time left as its SDK call timeout.
    */
  def until(deadline: RetryDeadline): S3Ops

/** `machine` is the holder's, if others can reach it. `previousMachine` had it before. */
final case class LeaseBody(
    epoch: Long,
    holder: String,
    expEpochMs: Long,
    machine: Option[MachineAddress] = None,
    previousMachine: Option[MachineAddress] = None
) derives Codec.AsObject:
  def isHeldAt(nowMs: Long): Boolean = nowMs <= expEpochMs

final case class Lease(body: LeaseBody, etag: String):
  export body.{epoch, holder}

  def isSameTenure(other: Lease): Boolean = holder == other.holder && epoch == other.epoch

enum LeaseWrite:
  case Written(lease: Lease)

  /** The write failed, but a read found this tenure in LEASE, at the ETag `lease` carries. */
  case StillHeld(lease: Lease, failure: S3Failure)

  case Lost(failure: S3Failure, stored: Option[Lease])

  case Unsettled(failure: S3Failure, readFailure: S3Failure)

trait ShipCalls:
  /** Stores `segment` once: a repeat succeeds and changes nothing. `encoding` is the
    * `segmentEncoding` of the HEAD that will cover it.
    */
  def shipSegment(
      uuid: String,
      epoch: Long,
      segment: SegmentBody,
      encoding: SegmentEncoding
  ): IO[Either[S3Failure, Unit]]

  /** Stores `next` if HEAD is still `head`. */
  def replaceHead(uuid: String, head: Head, next: HeadBody): IO[Either[S3Failure, Head]]

  def readHead(uuid: String): IO[Either[S3Failure, Option[Head]]]

final case class S3EventLogConfig(
    ttlMs: Long = S3EventLogConfig.DefaultTtlMs,
    renewMs: Long = S3EventLogConfig.DefaultRenewMs,
    shipRetry: ShipRetryPolicy = ShipRetryPolicy.Default,
    copySchedule: DatabaseCopySchedule = DatabaseCopySchedule.Default,
    compaction: CompactionSchedule = CompactionSchedule.Default,
    headCapacity: HeadCapacity = HeadCapacity.Default
):
  require(
    renewMs > 0 && renewMs < ttlMs,
    s"S3 event-log renewMs ($renewMs) must be > 0 and < ttlMs ($ttlMs) — otherwise the lease " +
      "expires before it is renewed (self-fencing every renew)"
  )

object S3EventLogConfig:
  val DefaultTtlMs = 30_000L
  val DefaultRenewMs = 10_000L

  def fromEnv(): S3EventLogConfig = S3EventLogEnv.leaseOf(AppEnv.processEnv)

enum AcquireOutcome:
  case Acquired(lease: Lease)
  case Held(lease: LeaseBody)
  case Contended

object S3EventLog:
  private[marcel] final case class SegMeta(
      epoch: Long,
      firstSeq: Long,
      lastSeq: Long,
      encoding: SegmentEncoding,
      key: String
  )

  private val SegRe = raw".*/(\d+)/seg-(\d+)-(\d+)\.([a-z.]+)$$".r

  private[marcel] def parseSegKey(key: String): Option[SegMeta] =
    key match
      case SegRe(epoch, firstSeq, lastSeq, extension) =>
        SegmentEncoding.values
          .find(_.extension == extension)
          .map(SegMeta(epoch.toLong, firstSeq.toLong, lastSeq.toLong, _, key))
      case _ => None

  /** The bytes `events` add to a segment before it is compressed, with a line break for each. */
  private[marcel] def segmentBytes(events: NonEmptyList[Event]): Long =
    EventLines.of(events.toList).byteCount

  /** `segment` as the chain reads it: from `readFrom` to `readTo`. */
  private[marcel] final case class ChainLink(segment: SegMeta, readFrom: Long, readTo: Long):
    def after(seq: Long): Option[ChainLink] =
      Option.when(readTo > seq)(copy(readFrom = math.max(readFrom, seq + 1)))
    def upTo(seq: Long): Option[ChainLink] =
      Option.when(readFrom <= seq)(copy(readTo = math.min(readTo, seq)))
    def skippedEvents: Long = readFrom - segment.firstSeq
    def readEvents: Long = readTo - readFrom + 1
    def isReadWhole: Boolean = readFrom == segment.firstSeq && readTo == segment.lastSeq

  // In one epoch, a later start can be a segment its writer never committed.
  private val byAuthority: Ordering[SegMeta] =
    Ordering.by(segment => (segment.epoch, -segment.firstSeq, segment.lastSeq))

  // A late merge can delete the segment at a boundary, but never a seq's cover.
  private[marcel] def chooseChain(segments: List[SegMeta]): List[ChainLink] =
    @tailrec
    def walk(
        expected: Long,
        upcoming: List[SegMeta],
        started: TreeSet[SegMeta],
        chain: List[ChainLink]
    ): List[ChainLink] =
      upcoming match
        case next :: rest if next.firstSeq <= expected =>
          walk(expected, rest, started + next, chain)
        case _ =>
          started.lastOption match
            case None => chain.reverse
            case Some(newest) if newest.lastSeq < expected =>
              walk(expected, upcoming, started - newest, chain)
            case Some(newest) =>
              walk(
                newest.lastSeq + 1,
                upcoming,
                started,
                ChainLink(newest, expected, newest.lastSeq) :: chain
              )
    val ordered = segments.sortBy(_.firstSeq)
    ordered.headOption.fold(Nil)(first =>
      walk(first.firstSeq, ordered, TreeSet.empty(using byAuthority), Nil)
    )

  /** The segments of the committed log, then HEAD's events from `recentFrom`. */
  private final case class LogContents(
      segments: List[ChainLink],
      recentFrom: Long,
      recent: EventLines
  ):
    def after(seq: Long): LogContents =
      val readFrom = math.max(recentFrom, seq + 1)
      LogContents(
        segments.flatMap(_.after(seq)),
        readFrom,
        EventLines(recent.lines.drop((readFrom - recentFrom).toInt))
      )

  private object LogContents:
    val empty: LogContents = LogContents(Nil, recentFrom = 1L, EventLines.empty)

  final case class CompactionOutcome(
      firstSeq: Long,
      lastSeq: Long,
      segmentsCompacted: Int,
      mergedKey: String
  )

  private[marcel] val DefaultCompactionMinSegments = 16
  // Keep compaction away from the live tail the shipper extends.
  private[marcel] val DefaultCompactionKeepTail = 4

  // Bounds a merge in memory, and each merged segment boot prefetches.
  private[marcel] val DefaultCompactionMaxEvents = 1_000

  // Merges run beside the app's writes, on a CPU that may be the only one.
  private val CompactionReadConcurrency = 4

  private[marcel] def planCompaction(
      chain: List[ChainLink],
      minSegments: Int,
      keepTail: Int,
      maxEvents: Int = DefaultCompactionMaxEvents
  ): List[NonEmptyList[SegMeta]] =
    @tailrec
    def collectGroups(
        links: List[ChainLink],
        groups: List[NonEmptyList[SegMeta]]
    ): List[NonEmptyList[SegMeta]] =
      links match
        case Nil => groups.reverse
        case first :: rest =>
          val joined = rest.takeWhile(next =>
            first.isReadWhole && next.isReadWhole &&
              next.segment.lastSeq - first.segment.firstSeq + 1 <= maxEvents
          )
          collectGroups(
            rest.drop(joined.size),
            if joined.isEmpty then groups
            else NonEmptyList(first, joined).map(_.segment) :: groups
          )
    val compactible = chain.dropRight(math.max(keepTail, 0))
    if compactible.size < minSegments then Nil else collectGroups(compactible, Nil)

  private val ReadAttempts = 5

  private[marcel] val BucketLocationTimeout = 5.seconds

  private val BucketLocationSocketTimeout = 2.seconds

  private val BulkReadAttemptTimeout = 2.minutes

  // A shutdown waits for the attempt in progress.
  private val BulkWriteAttemptTimeout = 20.seconds

  private final case class Calls(
      control: S3Ops,
      shipPath: S3Ops,
      bulkReads: S3Ops,
      bulkWrites: S3Ops,
      locationReads: S3Ops
  )

  def from(env: S3EventLogEnv, keyPrefix: String = ""): S3EventLog =
    val (log, _) = withClients(env, keyPrefix)
    log

  /** [[from]], closing its S3 clients on release. */
  private[marcel] def owned(env: S3EventLogEnv, keyPrefix: String = ""): Resource[IO, S3EventLog] =
    Resource
      .make(IO.blocking(withClients(env, keyPrefix))) { (_, clients) =>
        IO.blocking(clients.foreach(_.close()))
      }
      .map((log, _) => log)

  private def withClients(env: S3EventLogEnv, keyPrefix: String): (S3EventLog, List[S3Client]) =
    val credentials = credentialsProviderFor(env)
    def client(
        overrides: ClientOverrideConfiguration,
        http: UrlConnectionHttpClient.Builder = UrlConnectionHttpClient.builder()
    ): S3Client =
      val builder = S3Client
        .builder()
        .httpClientBuilder(http)
        .overrideConfiguration(overrides)
        .credentialsProvider(credentials)
        .region(Region.of(env.region))
      env.endpoint.foreach { endpoint =>
        builder.endpointOverride(java.net.URI.create(endpoint.uri)): Unit
        builder.forcePathStyle(true): Unit
      }
      builder.build()
    val standard = client(ClientOverrideConfiguration.builder().build())
    val noRetries =
      ClientOverrideConfiguration.builder().retryStrategy(AwsRetryStrategy.doNotRetry()).build()
    val singleAttempt = client(noRetries)
    val singleAttemptReads = client(
      noRetries,
      // The SDK's abort cannot cut a GET body read that is in progress.
      UrlConnectionHttpClient.builder().socketTimeout(AwsS3Ops.BaseAttemptTimeout.toJava)
    )
    val singleBulkWrite = client(
      noRetries,
      UrlConnectionHttpClient.builder().socketTimeout(BulkWriteAttemptTimeout.toJava)
    )
    val locationReads = client(
      ClientOverrideConfiguration.builder().build(),
      UrlConnectionHttpClient.builder().socketTimeout(BucketLocationSocketTimeout.toJava)
    )
    val log = new S3EventLog(
      Calls(
        control = new AwsS3Ops(standard, env.bucket),
        shipPath = new AwsS3Ops(
          singleAttempt,
          singleAttemptReads,
          env.bucket,
          AwsS3Ops.BaseAttemptTimeout
        ),
        bulkReads = new AwsS3Ops(standard, env.bucket, BulkReadAttemptTimeout),
        bulkWrites = new AwsS3Ops(singleBulkWrite, env.bucket, BulkWriteAttemptTimeout),
        locationReads = new AwsS3Ops(locationReads, env.bucket)
      ),
      keyPrefix,
      env.segmentReadConcurrency
    )
    (log, List(standard, singleAttempt, singleAttemptReads, singleBulkWrite, locationReads))

  /** A log that makes every call through `ops`, bounded and retried only as `ops` is. */
  def over(ops: S3Ops, keyPrefix: String = ""): S3EventLog =
    new S3EventLog(
      Calls(ops, ops, ops, ops, ops),
      keyPrefix,
      S3EventLogEnv.DefaultSegmentReadConcurrency
    )

  private def credentialsProviderFor(
      env: S3EventLogEnv
  ): AwsCredentialsProvider =
    env.endpoint.flatMap(_.credentials) match
      case Some(credentials) =>
        StaticCredentialsProvider.create(
          AwsBasicCredentials.create(credentials.accessKey, credentials.secretKey)
        )
      case None =>
        // Resolve at boot so credential-vendor latency appears in boot timings.
        val credentialsResolutionStartMs = System.currentTimeMillis()
        val credentialsProvider = DefaultCredentialsProvider.builder().build()
        credentialsProvider.resolveCredentials()
        MarcelLog.untaggedSync(
          "[s3-event-log] boot-timing: credentials resolution " +
            s"${System.currentTimeMillis() - credentialsResolutionStartMs}ms"
        )
        credentialsProvider

  def fromEnv(keyPrefix: String = ""): Option[S3EventLog] =
    S3EventLogEnv.fromProcessEnv().map(from(_, keyPrefix))

/** Canonical logs of one bucket, keyed by app id. */
final class S3EventLog private (
    calls: S3EventLog.Calls,
    keyPrefix: String,
    segmentReadConcurrency: Int
):
  import S3EventLog.*

  /** Fails once `BucketLocationTimeout` has passed, or up to a socket timeout later when the body
    * of the answer stalls.
    */
  def bucketLocation: IO[Either[S3Failure, BucketLocation]] =
    IO.monotonic.flatMap(now =>
      calls.locationReads.until(RetryDeadline(now + BucketLocationTimeout)).location
    )

  /** The ship path's calls, each made once under `deadline` as [[S3Ops.until]] sets it; a GET whose
    * body stalls can outlast `deadline` by up to its socket timeout.
    */
  def until(deadline: RetryDeadline): ShipCalls =
    val ops = calls.shipPath.until(deadline)
    new ShipCalls:
      def shipSegment(
          uuid: String,
          epoch: Long,
          segment: SegmentBody,
          encoding: SegmentEncoding
      ): IO[Either[S3Failure, Unit]] = putSegment(ops, uuid, epoch, segment, encoding)
      def replaceHead(uuid: String, head: Head, next: HeadBody): IO[Either[S3Failure, Head]] =
        putHead(ops, uuid, head, next)
      def readHead(uuid: String): IO[Either[S3Failure, Option[Head]]] = getHead(ops, uuid)

  private def k(parts: String*): String =
    (keyPrefix.split('/').filter(_.nonEmpty).toList ++ parts.toList).mkString("/")
  private def leaseKey(uuid: String): String = k(uuid, "LEASE")
  private def headKey(uuid: String): String = k(uuid, "HEAD")
  private def segKey(
      uuid: String,
      epoch: Long,
      firstSeq: Long,
      lastSeq: Long,
      encoding: SegmentEncoding
  ): String =
    k(uuid, epoch.toString, s"seg-$firstSeq-$lastSeq.${encoding.extension}")
  private def appPrefix(uuid: String): String = k(uuid) + "/"

  private def jsonBytes[A: Encoder](a: A): Array[Byte] = a.asJson.noSpaces.getBytes("UTF-8")
  private def decodeJson[A: Decoder](bytes: Array[Byte]): IO[A] =
    IO.fromEither(decode[A](new String(bytes, "UTF-8")))

  private def orRaise[A](call: String, key: String)(result: Either[S3Failure, A]): IO[A] =
    S3Failure.orRaise(s"[s3-event-log] $call $key")(result)

  // Create epoch 1, CAS-bump expired leases, and report live leases as Held.
  def acquireLease(
      uuid: String,
      holder: String,
      nowMs: Long,
      ttlMs: Long,
      machine: Option[MachineAddress] = None
  ): IO[Either[S3Failure, AcquireOutcome]] =
    val key = leaseKey(uuid)
    def outcome(written: Either[S3Failure, String], body: LeaseBody) =
      written match
        case Right(etag) => Right(AcquireOutcome.Acquired(Lease(body, etag)))
        case Left(failure) if failure.isConditionLost => Right(AcquireOutcome.Contended)
        case Left(failure) => Left(failure)
    calls.control.get(key).flatMap {
      case Left(failure) => IO.pure(Left(failure))
      case Right(None) =>
        val body = LeaseBody(epoch = 1L, holder, expEpochMs = nowMs + ttlMs, machine)
        calls.control
          .put(key, jsonBytes(body), Precondition.IfAbsent)
          .map(outcome(_, body))
      case Right(Some((bytes, etag))) =>
        decodeJson[LeaseBody](bytes).flatMap { prev =>
          if prev.isHeldAt(nowMs) then IO.pure(Right(AcquireOutcome.Held(prev)))
          else
            val previousMachine = prev.machine
              .filterNot(holder => machine.exists(_.isSameMachine(holder)))
              .orElse(prev.previousMachine)
            val next =
              LeaseBody(prev.epoch + 1, holder, nowMs + ttlMs, machine, previousMachine)
            calls.control
              .put(key, jsonBytes(next), Precondition.IfMatch(etag))
              .map(outcome(_, next))
        }
    }

  private[marcel] def liveLease(uuid: String, nowMs: Long): IO[Option[LeaseBody]] =
    lastLease(uuid).map(_.filter(_.isHeldAt(nowMs)))

  private[marcel] def lastLease(uuid: String): IO[Option[LeaseBody]] =
    val key = leaseKey(uuid)
    calls.control
      .get(key)
      .flatMap(orRaise("GET", key))
      .flatMap(_.traverse((bytes, _) => decodeJson[LeaseBody](bytes)))

  /** The seq of the last event in the canonical log, 0 for an app without one. */
  private[marcel] def lastSeq(uuid: String): IO[Long] =
    readCanonicalHead(uuid).map(_.fold(0L)(_.lastSeq))

  /** Each S3 call is made once, with no SDK retry. */
  def renewLease(
      uuid: String,
      lease: Lease,
      nowMs: Long,
      ttlMs: Long
  ): IO[LeaseWrite] =
    val body = lease.body.copy(expEpochMs = nowMs + ttlMs)
    calls.shipPath.put(leaseKey(uuid), jsonBytes(body), Precondition.IfMatch(lease.etag)).flatMap {
      case Right(newEtag) =>
        IO.pure(LeaseWrite.Written(Lease(body, newEtag)))
      case Left(failure) =>
        calls.shipPath.get(leaseKey(uuid)).flatMap {
          case Left(readFailure) => IO.pure(LeaseWrite.Unsettled(failure, readFailure))
          case Right(None) => IO.pure(LeaseWrite.Lost(failure, None))
          case Right(Some((bytes, etag))) =>
            decodeJson[LeaseBody](bytes).map { stored =>
              val storedLease = Lease(stored, etag)
              if storedLease.isSameTenure(lease) then LeaseWrite.StillHeld(storedLease, failure)
              else LeaseWrite.Lost(failure, Some(storedLease))
            }
        }
    }

  // Expire only our ETag so shutdown cannot disturb a newer lease holder.
  def releaseLease(uuid: String, lease: Lease): IO[Unit] =
    val expired = lease.body.copy(expEpochMs = 0L)
    calls.control
      .put(leaseKey(uuid), jsonBytes(expired), Precondition.IfMatch(lease.etag))
      .attempt
      .void

  private def readHead(uuid: String): IO[Either[S3Failure, Option[Head]]] =
    getHead(calls.control, uuid)

  private def getHead(ops: S3Ops, uuid: String): IO[Either[S3Failure, Option[Head]]] =
    ops
      .get(headKey(uuid))
      .flatMap(_.traverse(_.traverse { (bytes, etag) =>
        IO.fromEither(HeadBody.parse(bytes).left.map(UnusableHeadException(headKey(uuid), _)))
          .map(Head(_, etag))
      }))

  /** HEAD, or `None` for an app without a log. Segments without a HEAD are a damaged log, and the
    * read fails with `SegmentsWithoutHead`.
    */
  private def readLogHead(uuid: String): IO[Either[S3Failure, Option[Head]]] =
    readHead(uuid).flatMap {
      case Right(None) =>
        calls.control.list(appPrefix(uuid)).map(_.find(parseSegKey(_).isDefined)).flatMap {
          case None => IO.pure(Right(None))
          case Some(segmentKey) =>
            // Another writer may have created HEAD and this segment since the read.
            readHead(uuid).map(
              _.flatMap(
                _.toRight(S3Failure.SegmentsWithoutHead(headKey(uuid), segmentKey)).map(Some(_))
              )
            )
        }
      case read => IO.pure(read)
    }

  /** Moves HEAD to `epoch` with the log it covers, or starts an empty log. A HEAD of a later epoch
    * stays as it is, and the claim fails with `HeadOwnedByLaterEpoch`. Segments without a HEAD stay
    * too, and the claim fails with `SegmentsWithoutHead`.
    */
  def claimHead(uuid: String, epoch: Long): IO[Either[S3Failure, Head]] =
    readLogHead(uuid).flatMap {
      case Left(failure) => IO.pure(Left(failure))
      case Right(None) =>
        val body = HeadBody.ofSegments(epoch, segmentsEnd = 0L, SegmentEncoding.Newest)
        calls.control
          .put(headKey(uuid), body.toBytes, Precondition.IfAbsent)
          .map(_.map(Head(body, _)))
      case Right(Some(prev)) if prev.epoch > epoch =>
        IO.pure(Left(S3Failure.HeadOwnedByLaterEpoch(epoch, prev)))
      case Right(Some(prev)) =>
        putHead(calls.control, uuid, prev, prev.body.claimedBy(epoch))
    }

  /** Moves a HEAD a pre-104.0.0 shipper left past `chainEnd` back to it, or finds it there. A HEAD
    * with events stays as it is, and the call fails with `HeadHoldsEvents`.
    */
  def lowerHead(uuid: String, head: Head, chainEnd: Long): IO[Either[S3Failure, Head]] =
    if !head.recent.isEmpty then IO.pure(Left(S3Failure.HeadHoldsEvents(head)))
    else
      val atChainEnd = HeadBody.ofSegments(head.epoch, chainEnd, head.segmentEncoding)
      putHead(calls.control, uuid, head, atChainEnd).flatMap {
        case Right(lowered) => IO.pure(Right(lowered))
        case Left(failure) =>
          readHead(uuid).attempt.map {
            case Right(Right(Some(found)))
                if found.epoch == head.epoch && found.lastSeq == chainEnd =>
              Right(found)
            case _ => Left(failure)
          }
      }

  private def putHead(
      ops: S3Ops,
      uuid: String,
      head: Head,
      next: HeadBody
  ): IO[Either[S3Failure, Head]] =
    ops
      .put(headKey(uuid), next.toBytes, Precondition.IfMatch(head.etag))
      .map(_.map(Head(next, _)))

  // A 409 gives no evidence the segment was stored.
  private def putSegment(
      ops: S3Ops,
      uuid: String,
      epoch: Long,
      segment: SegmentBody,
      encoding: SegmentEncoding
  ): IO[Either[S3Failure, Unit]] =
    val key = segKey(uuid, epoch, segment.firstSeq, segment.lastSeq, encoding)
    ops.put(key, encoding.encode(segment.lines.iterator), Precondition.IfAbsent).map {
      case Right(_) | Left(S3Failure.PreconditionFailed) => Right(())
      case Left(failure) => Left(failure)
    }

  /** The log HEAD covers, in event order and without its first `afterSeq` events. It holds at most
    * `segmentReadConcurrency` undecoded segments ahead of the consumer. When the writer merges
    * segments that are still to be read, it goes on from the merged ones.
    */
  def canonicalEvents(uuid: String, afterSeq: Long = 0L): Stream[IO, Event] =
    eventsAfter(uuid, afterSeq, segmentReadConcurrency)

  /** Whether the canonical log has this event at this seq, and so the same events before it. */
  private[marcel] def holds(uuid: String, anchor: LogAnchor): IO[Boolean] =
    eventsAfter(uuid, anchor.seq - 1, maxConcurrent = 1).head
      .exists(_.envelope.id == anchor.eventId)
      .compile
      .lastOrError

  // A merge can delete a listed segment, whose events are then in another one.
  private def eventsAfter(uuid: String, afterSeq: Long, maxConcurrent: Int): Stream[IO, Event] =
    def readAgainFrom(missing: ChainLink, attemptsLeft: Int): IO[LogContents] =
      val log =
        if attemptsLeft > 0 then canonicalLog(uuid).map(_.after(missing.readFrom - 1))
        else IO.pure(LogContents.empty)
      log.ensure(vanished(missing.segment))(
        _.segments.headOption.exists(_.readFrom == missing.readFrom)
      )

    def read(log: LogContents, attemptsLeft: Int): Stream[IO, Event] =
      Stream.eval(Ref.of[IO, Option[ChainLink]](None)).flatMap { missing =>
        val inSegments = Stream
          .emits(log.segments)
          .parEvalMap(maxConcurrent)(link => findSegmentBody(link.segment).tupleLeft(link))
          .evalMap((link, body) =>
            missing.set(Some(link)).whenA(body.isEmpty).as(body.tupleLeft(link))
          )
          .unNoneTerminate
          .flatMap((link, body) => decodeLink(link, body))
        val rest = Stream.eval(missing.get).flatMap {
          case None => decodeLines(log.recent.lines.iterator)
          case Some(link) =>
            val hasAdvanced = !log.segments.headOption.contains(link)
            val nextAttemptsLeft = if hasAdvanced then ReadAttempts else attemptsLeft - 1
            Stream.eval(readAgainFrom(link, nextAttemptsLeft)).flatMap(read(_, nextAttemptsLeft))
        }
        inSegments ++ rest
      }

    Stream.eval(canonicalLog(uuid).map(_.after(afterSeq))).flatMap(read(_, ReadAttempts))

  private[marcel] def databaseCopies(uuid: String): DatabaseCopyStore =
    DatabaseCopyStore(k(uuid), calls.bulkReads, calls.bulkWrites)

  private def readCanonicalHead(uuid: String): IO[Option[Head]] =
    readHead(uuid).flatMap(orRaise("GET", headKey(uuid)))

  // Read HEAD before listing: a segment HEAD covers was PUT before HEAD moved.
  private def canonicalLog(uuid: String, attemptsLeft: Int = ReadAttempts): IO[LogContents] =
    def retry: IO[LogContents] =
      if attemptsLeft > 1 then canonicalLog(uuid, attemptsLeft - 1)
      else
        IO.raiseError(
          new IllegalStateException(s"[s3-event-log] $uuid kept changing during a read")
        )
    val listSegments = calls.control.list(appPrefix(uuid)).map(_.flatMap(parseSegKey))
    readLogHead(uuid).flatMap(orRaise("GET", headKey(uuid))).flatMap {
      case None => IO.pure(LogContents.empty)
      case Some(head) =>
        // A merge after the HEAD read can hold covered events and later ones.
        val listChain = listSegments.map(chooseChain(_).flatMap(_.upTo(head.segmentsEnd)))
        // A merge between two pages of a listing can hide its events from it.
        (listChain, listChain).flatMapN { (chain, confirmed) =>
          val log = LogContents(chain, recentFrom = head.segmentsEnd + 1, head.recent)
          val chainEnd = chain.lastOption.fold(0L)(_.readTo)
          val isCut = chain.lastOption.exists(link => link.readTo < link.segment.lastSeq)
          if chain != confirmed then retry
          else if chainEnd == head.segmentsEnd && !isCut then IO.pure(log)
          else
            readCanonicalHead(uuid).flatMap {
              case Some(current)
                  if current.etag == head.etag && chainEnd < head.segmentsEnd &&
                    !head.recent.isEmpty =>
                IO.raiseError(
                  new IllegalStateException(
                    s"[s3-event-log] $uuid has segments up to seq $chainEnd, and its HEAD holds " +
                      s"only the events after seq ${head.segmentsEnd}"
                  )
                )
              // A short chain under an unchanged HEAD is a log HEAD ran ahead of.
              case Some(current) if current.etag == head.etag => IO.pure(log)
              // A HEAD that a new writer lowered may not cover the cut segment.
              case Some(current)
                  if isCut && current.epoch == head.epoch && current.lastSeq >= head.lastSeq =>
                IO.pure(log)
              case _ => retry
            }
        }
    }

  // Parallel reads preserve chain order so event order stays stable.
  private def getSegmentBodiesInOrder(segments: NonEmptyList[SegMeta]): IO[List[Array[Byte]]] =
    segments.toList.parTraverseN(CompactionReadConcurrency)(getSegmentBody)

  private def getSegmentBody(segment: SegMeta): IO[Array[Byte]] =
    findSegmentBody(segment).flatMap(IO.fromOption(_)(vanished(segment)))

  private def findSegmentBody(segment: SegMeta): IO[Option[Array[Byte]]] =
    calls.bulkReads.get(segment.key).flatMap(orRaise("GET", segment.key)).map(_.map(_._1))

  private def vanished(segment: SegMeta): IllegalStateException =
    IllegalStateException(s"[s3-event-log] vanished segment ${segment.key}")

  private def decodeLink(link: ChainLink, body: Array[Byte]): Stream[IO, Event] =
    decodeSegment(link.segment.encoding, body, link.skippedEvents).take(link.readEvents)

  // One segment can hold a whole log, so decode by page.
  private def decodeSegment(
      encoding: SegmentEncoding,
      stored: Array[Byte],
      skippedEvents: Long
  ): Stream[IO, Event] =
    Stream
      .fromAutoCloseable(IO(encoding.decode(stored)))
      .flatMap(lines => decodeLines(lines.drop(skippedEvents.toInt)))

  private def decodeLines(lines: Iterator[String]): Stream[IO, Event] =
    Stream
      .fromIterator[IO](lines, EventStore.ReplayPageSize)
      .evalMapChunk(line => IO.fromEither(decode[Event](line)))

  /** Merges each group of small segments in turn, and ends early once a later epoch owns HEAD.
    * `writerEpoch` is read before each merge, and is `None` once this process stopped writing.
    */
  def compact(
      uuid: String,
      writerEpoch: IO[Option[Long]],
      minSegments: Int = DefaultCompactionMinSegments,
      keepTail: Int = DefaultCompactionKeepTail,
      maxEvents: Int = DefaultCompactionMaxEvents
  ): Stream[IO, CompactionOutcome] =
    Stream
      .evalSeq(
        canonicalLog(uuid)
          .map(log => planCompaction(log.segments, minSegments, keepTail, maxEvents))
      )
      .evalMap { group =>
        // This can go stale during a merge; chooseChain covers late merges.
        (writerEpoch, readCanonicalHead(uuid)).flatMapN { (epoch, head) =>
          // HEAD must already refuse the releases that cannot read a merge.
          (epoch, head).tupled
            .filter((own, current) => current.epoch <= own)
            .traverse((own, current) => mergeGroup(uuid, own, current.segmentEncoding, group))
        }
      }
      .unNoneTerminate

  // Publish the merge before deleting its sources to keep crashes gap-free.
  private def mergeGroup(
      uuid: String,
      epoch: Long,
      encoding: SegmentEncoding,
      group: NonEmptyList[SegMeta]
  ): IO[CompactionOutcome] =
    val firstSeq = group.head.firstSeq
    val lastSeq = group.last.lastSeq
    val mergedKey = segKey(uuid, epoch, firstSeq, lastSeq, encoding)
    getSegmentBodiesInOrder(group).flatMap { bodies =>
      val lines = group.toList.iterator
        .zip(bodies)
        .flatMap((segment, body) => Using.resource(segment.encoding.decode(body))(_.toVector))
      val merged = encoding.encode(lines)
      calls.control.put(mergedKey, merged, Precondition.IfAbsent).flatMap {
        // A 412 means this deterministic merge key already exists.
        case Right(_) | Left(S3Failure.PreconditionFailed) => IO.unit
        case Left(failure) => IO.raiseError(failure.raised(s"[s3-event-log] PUT $mergedKey"))
      } *> {
        val sources = group.map(_.key).filter(_ != mergedKey)
        if sources.isEmpty then IO.unit else calls.control.deleteAll(sources)
      }.as(CompactionOutcome(firstSeq, lastSeq, group.size, mergedKey))
    }

  // Fence before wiping so another writer cannot race the deletion.
  def wipePrefix(uuid: String): IO[Unit] =
    calls.control
      .list(appPrefix(uuid))
      .flatMap(keys => if keys.isEmpty then IO.unit else calls.control.deleteAll(keys))

  // Fence first and wait out any live lease holder before wiping.
  def fencedWipePrefix(uuid: String, holder: String, ttlMs: Long): IO[Unit] =
    def fence: IO[Unit] =
      IO.realTime.map(_.toMillis).flatMap { now =>
        acquireLease(uuid, holder, now, ttlMs).flatMap(orRaise("acquire", leaseKey(uuid))).flatMap {
          case AcquireOutcome.Acquired(lease) =>
            claimHead(uuid, lease.epoch).flatMap {
              // Without HEAD no older writer can commit, so there is nothing to fence.
              case Right(_) | Left(S3Failure.SegmentsWithoutHead(_, _)) => IO.unit
              case Left(failure) if failure.isConditionLost => releaseLease(uuid, lease) *> fence
              case Left(failure) =>
                IO.raiseError(failure.raised(s"[s3-event-log] claim ${headKey(uuid)}"))
            }
          case AcquireOutcome.Held(held) =>
            IO.realTime
              .map(_.toMillis)
              .flatMap(t => IO.sleep((math.max(held.expEpochMs - t, 0L) + 50L).millis)) >> fence
          case AcquireOutcome.Contended =>
            IO.sleep(50.millis) >> fence
        }
      }
    fence *> wipePrefix(uuid)
