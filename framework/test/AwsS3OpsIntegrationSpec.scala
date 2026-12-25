package marcel.test

import cats.effect.IO
import cats.syntax.all.*
import io.circe.parser.decode
import marcel.core.*
import marcel.runtime.*
import marcel.codec.Codecs.given
import marcel.runtime.store.*
import munit.CatsEffectSuite

import software.amazon.awssdk.auth.credentials.{AwsBasicCredentials, StaticCredentialsProvider}
import software.amazon.awssdk.http.urlconnection.UrlConnectionHttpClient
import software.amazon.awssdk.regions.Region
import software.amazon.awssdk.services.s3.S3Client
import software.amazon.awssdk.services.s3.model.{
  BucketAlreadyExistsException,
  BucketAlreadyOwnedByYouException,
  CreateBucketRequest
}

import java.net.URI
import java.util.UUID
import scala.concurrent.duration.*

/** Runs [[AwsS3Ops]] against a real S3 (MinIO locally).
  *
  * Env-gated: the whole suite is IGNORED unless `MARCEL_S3_IT_ENDPOINT` is set, so CI without MinIO
  * skips it cleanly. Run locally against the docker MinIO:
  * {{{
  *   MARCEL_SBT_BATCH=1 MARCEL_S3_IT_ENDPOINT=http://localhost:9100 \
  *     scripts/sbt.sh 'supervision/testOnly marcel.test.AwsS3OpsIntegrationSpec'
  * }}}
  * Defaults match the docker MinIO (creds minioadmin/minioadmin, bucket `marcel-event-log`, region
  * us-east-1); override via `MARCEL_S3_IT_{ACCESS_KEY,SECRET_KEY,BUCKET,REGION}`. Every test scopes
  * its objects under a unique key prefix and wipes them afterward, so re-runs never collide.
  */
class AwsS3OpsIntegrationSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 30.seconds

  private val endpoint: Option[String] =
    sys.env.get("MARCEL_S3_IT_ENDPOINT").filter(_.trim.nonEmpty)

  // Whole-suite gate: no MinIO endpoint → ignore (CI without MinIO stays green).
  override def munitIgnore: Boolean = endpoint.isEmpty

  private def env(name: String, default: String): String =
    sys.env.get(name).filter(_.trim.nonEmpty).getOrElse(default)

  private val bucket = env("MARCEL_S3_IT_BUCKET", "marcel-event-log")
  private val region = env("MARCEL_S3_IT_REGION", "us-east-1")
  private val accessKey = env("MARCEL_S3_IT_ACCESS_KEY", "minioadmin")
  private val secretKey = env("MARCEL_S3_IT_SECRET_KEY", "minioadmin")

  // lazy: only built when the suite actually runs (untouched when munitIgnore short-circuits).
  private lazy val client: S3Client =
    S3Client
      .builder()
      .httpClientBuilder(UrlConnectionHttpClient.builder())
      .endpointOverride(URI.create(endpoint.getOrElse("http://localhost:9100")))
      .forcePathStyle(true) // MinIO/path-style: bucket in the path, not a vhost subdomain
      .region(Region.of(region))
      .credentialsProvider(
        StaticCredentialsProvider.create(AwsBasicCredentials.create(accessKey, secretKey))
      )
      .build()

  private lazy val ops: AwsS3Ops = new AwsS3Ops(client, bucket)

  /** Idempotently ensure the bucket exists, so a fresh MinIO needs no manual `mb`. Run ONCE in
    * `beforeAll` — a no-op create before every test is just a wasted round-trip.
    */
  private def ensureBucket: IO[Unit] =
    IO.blocking {
      try client.createBucket(CreateBucketRequest.builder().bucket(bucket).build()): Unit
      catch
        case _: BucketAlreadyOwnedByYouException => ()
        case _: BucketAlreadyExistsException => ()
    }

  override def beforeAll(): Unit =
    if !munitIgnore then ensureBucket.unsafeRunSync()(using cats.effect.unsafe.IORuntime.global)
    super.beforeAll()

  // Close the SDK client: UrlConnectionHttpClient holds a thread pool that lives until `.close()`,
  // and the test module runs every suite in ONE JVM, so without this the threads linger for the
  // rest of the run. Guarded so an ignored suite never force-builds the lazy client just to close it.
  override def afterAll(): Unit =
    if !munitIgnore then client.close()
    super.afterAll()

  /** Run a test body under a unique key prefix, wiping every object under it afterward. */
  private def withPrefix(body: String => IO[Unit]): IO[Unit] =
    val prefix = s"it-test/${UUID.randomUUID()}"
    body(prefix).guarantee(ops.list(prefix).flatMap(ops.deleteAll))

  /** Run a test body with a fresh [[S3EventLog]] over the real ops + a unique app uuid, wiping the
    * app prefix afterward.
    */
  private def withLog(body: (S3EventLog, String) => IO[Unit]): IO[Unit] =
    val uuid = UUID.randomUUID().toString
    val log = S3EventLog.over(ops, keyPrefix = "it-test")
    body(log, uuid).guarantee(log.wipePrefix(uuid))

  private def bytes(s: String): Array[Byte] = s.getBytes("UTF-8")
  private def str(b: Array[Byte]): String = new String(b, "UTF-8")

  private def evt(id: String): Event =
    decode[Event](
      s"""{"kind":"command.invoked","id":"$id","t":1,"txn":"$id","causation":null,"name":"X","args":{},"actor":null,"clientReqId":"c"}"""
    ).fold(e => throw new RuntimeException(e.toString), identity)

  // raw AwsS3Ops CRUD

  test("put/get round-trips bytes and returns a non-empty ETag"):
    withPrefix { p =>
      val key = s"$p/obj.txt"
      for
        putRes <- ops.put(key, bytes("hello-marcel"), Precondition.Always)
        got <- ops.get(key)
      yield
        assert(putRes.isRight, s"unconditional put should succeed: $putRes")
        got match
          case Right(Some((b, etag))) =>
            assertEquals(str(b), "hello-marcel")
            assert(etag.nonEmpty, "etag must be non-empty")
          case other => fail(s"get of a key just put returned $other")
    }

  test("get of an absent key → None (NoSuchKey, not an exception)"):
    withPrefix { p =>
      ops.get(s"$p/does-not-exist.txt").map(r => assertEquals(r, Right(None)))
    }

  test("list returns every key under the prefix; deleteAll removes them"):
    withPrefix { p =>
      val keys = (1 to 3).map(i => s"$p/k-$i").toList
      for
        _ <- keys.traverse_(k => ops.put(k, bytes(k), Precondition.Always))
        listed <- ops.list(p)
        _ <- ops.deleteAll(keys)
        after <- ops.list(p)
      yield
        assertEquals(listed.sorted, keys.sorted)
        assertEquals(after, Nil, "deleteAll removed every key")
    }

  test(
    "If-None-Match:* (IfAbsent) is write-once: a 2nd PUT to the same key → PreconditionFailed (412)"
  ):
    withPrefix { p =>
      val key = s"$p/once"
      for
        first <- ops.put(key, bytes("v1"), Precondition.IfAbsent)
        second <- ops.put(key, bytes("v2"), Precondition.IfAbsent)
        got <- ops.get(key)
      yield
        assert(first.isRight, s"first IfAbsent put must create the key: $first")
        assertEquals(
          second,
          Left(S3Failure.PreconditionFailed),
          "MinIO must 412 (not 409) a re-create — segment write-once relies on this"
        )
        assertEquals(
          got.map(_.map(t => str(t._1))),
          Right(Some("v1")),
          "the write-once value stays v1"
        )
    }

  test("If-Match on an absent key is refused as 404 NoSuchKey"):
    withPrefix { p =>
      ops
        .put(s"$p/missing", bytes("h"), Precondition.IfMatch("\"absent\""))
        .map(missing => assertEquals(missing, Left(S3Failure.Rejected(404, "NoSuchKey"))))
    }

  test("If-Match CAS: the correct ETag swaps; a STALE ETag → PreconditionFailed (412)"):
    withPrefix { p =>
      val key = s"$p/head"
      for
        e0 <- ops.put(key, bytes("h0"), Precondition.IfAbsent).map(_.toOption.get)
        e1 <- ops.put(key, bytes("h1"), Precondition.IfMatch(e0)).map(_.toOption.get)
        stale <- ops.put(key, bytes("h2"), Precondition.IfMatch(e0)) // e0 is now stale
        got <- ops.get(key)
      yield
        assertNotEquals(e1, e0, "a successful CAS yields a new ETag")
        assertEquals(
          stale,
          Left(S3Failure.PreconditionFailed),
          "MinIO must 412 (not 409) a stale If-Match — the HEAD fence relies on this"
        )
        assertEquals(
          got.map(_.map(t => str(t._1))),
          Right(Some("h1")),
          "the stale writer did not land its bytes"
        )
    }

  // S3EventLog end-to-end over real MinIO (the step-1 layer, not just the SDK glue)

  test("acquireLease over MinIO: absent → epoch 1; live → Held; expired → epoch+1"):
    withLog { (log, uuid) =>
      for
        a <- log.acquireOrFail(uuid, "A", nowMs = 1000, ttlMs = 100)
        held <- log.acquireOrFail(uuid, "B", nowMs = 1050, ttlMs = 100)
        expired <- log.acquireOrFail(uuid, "B", nowMs = 2000, ttlMs = 100)
      yield
        assertEquals(
          a match
            case AcquireOutcome.Acquired(l) => l.epoch;
            case _ => -1L,
          1L
        )
        assert(held.isInstanceOf[AcquireOutcome.Held], s"expected Held, got $held")
        assertEquals(
          expired match
            case AcquireOutcome.Acquired(l) => l.epoch;
            case _ => -1L,
          2L
        )
    }

  test("the HEAD fence over MinIO: a stale HEAD ETag → PreconditionFailed (advanceHead 412)"):
    withLog { (log, uuid) =>
      for
        h0 <- log.claimHead(uuid, epoch = 1, durableTailSeq = 0).map(_.toOption.get)
        h1 <- log.advanceHead(uuid, h0, lastSeq = 5).map(_.toOption.get) // legit owner advances
        zombie <- log.advanceHead(uuid, h0, lastSeq = 6) // stale h0 etag — a fenced-out zombie
      yield
        assertEquals(h1.lastSeq, 5L)
        assertEquals(
          zombie,
          Left(S3Failure.PreconditionFailed),
          "stale HEAD etag must 412 against real MinIO — this is the live fence"
        )
    }

  test("ship + readContiguousTail round-trips a cross-epoch log over MinIO, in order"):
    withLog { (log, uuid) =>
      val ids = (1 to 4).map(i => f"019ecc8f-c1cd-7fc2-ace1-f9f02316380$i").toList
      for
        // epoch 1 ships 1..2, then 3..3; epoch 2 (after a move) ships 4..4.
        _ <- log.seedSegment(uuid, 1, 1, 2, List(evt(ids(0)), evt(ids(1))))
        _ <- log.seedSegment(uuid, 1, 3, 3, List(evt(ids(2))))
        dup <- log.seedSegment(uuid, 1, 3, 3, List(evt(ids(2)))) // self-retry on a unique key
        _ <- log.seedSegment(uuid, 2, 4, 4, List(evt(ids(3))))
        _ <- log.claimHead(uuid, epoch = 2, durableTailSeq = 4)
        tail <- log.readContiguousTail(uuid)
      yield
        assertEquals(dup, Right(SegmentWrite.AlreadyStored))
        assertEquals(
          tail.map(_.envelope.id.value),
          ids,
          "the ordered cross-epoch log materializes from real S3"
        )
    }

  test("readContiguousTail stops at a gap (a never-shipped torn tail is simply absent)"):
    withLog { (log, uuid) =>
      val ids = List("019ecc8f-c1cd-7fc2-ace1-f9f023163801", "019ecc8f-c1cd-7fc2-ace1-f9f023163802")
      for
        _ <- log.seedSegment(uuid, 1, 1, 1, List(evt(ids(0))))
        _ <- log.seedSegment(uuid, 1, 3, 3, List(evt(ids(1)))) // seq 2 never shipped (torn)
        _ <- log.claimHead(uuid, epoch = 1, durableTailSeq = 3)
        tail <- log.readContiguousTail(uuid)
      yield assertEquals(tail.map(_.envelope.id.value), List(ids(0)), "stops before the gap")
    }

  test("wipePrefix removes every object under the app prefix over MinIO"):
    withLog { (log, uuid) =>
      for
        _ <- log.acquireOrFail(uuid, "A", 1000, 100)
        _ <- log.claimHead(uuid, 1, 0)
        _ <- log.seedSegment(uuid, 1, 1, 1, List(evt("019ecc8f-c1cd-7fc2-ace1-f9f023163801")))
        before <- ops.list(s"it-test/$uuid")
        _ <- log.wipePrefix(uuid)
        after <- ops.list(s"it-test/$uuid")
      yield
        assert(before.nonEmpty, "precondition: LEASE/HEAD/segment objects exist")
        assertEquals(after, Nil, "prefix wiped — reset is not a no-op")
    }
