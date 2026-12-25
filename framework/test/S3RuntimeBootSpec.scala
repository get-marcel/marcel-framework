package marcel.test

import cats.effect.IO
import io.circe.{Encoder, Json}
import marcel.boot.*
import marcel.core.*
import marcel.policy.*
import marcel.runtime.*
import marcel.runtime.store.{S3EventLog, S3EventLogConfig}
import marcel.server.*
import marcel.effects.CommandPortRegistry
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
import java.nio.file.Files as JFiles
import java.util.UUID
import scala.concurrent.duration.*

/** Stage B step 4 ON-path proof: a `Runtime` booted with a real S3 event log (MinIO) ships its
  * writes to S3 and a FRESH box (a runtime on an empty local db, same appId + bucket) rebuilds its
  * state from the S3 canonical tail — the disposable-box property the epic exists for. Unlike
  * [[S3EventLogSpec]] (in-mem fake) and [[AwsS3OpsIntegrationSpec]] (the S3 mechanics), this
  * exercises the `Runtime.create` GLUE: lease acquire → materialize (`readContiguousTail` +
  * `replaceAllWith`) → swap `Shipper.noop` → `S3EventLogShipper` → command ship → reboot rebuild.
  *
  * Env-gated on `MARCEL_S3_IT_ENDPOINT` (whole suite ignored without it — CI stays green). Run:
  * {{{
  *   MARCEL_SBT_BATCH=1 MARCEL_S3_IT_ENDPOINT=http://localhost:9100 \
  *     scripts/sbt.sh 'supervision/testOnly marcel.test.S3RuntimeBootSpec'
  * }}}
  */
class S3RuntimeBootSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 60.seconds

  private val endpoint: Option[String] =
    sys.env.get("MARCEL_S3_IT_ENDPOINT").filter(_.trim.nonEmpty)
  override def munitIgnore: Boolean = endpoint.isEmpty

  private def env(name: String, default: String): String =
    sys.env.get(name).filter(_.trim.nonEmpty).getOrElse(default)
  private val bucket = env("MARCEL_S3_IT_BUCKET", "marcel-event-log")

  private lazy val client: S3Client =
    S3Client
      .builder()
      .httpClientBuilder(UrlConnectionHttpClient.builder())
      .endpointOverride(URI.create(endpoint.getOrElse("http://localhost:9100")))
      .forcePathStyle(true)
      .region(Region.of(env("MARCEL_S3_IT_REGION", "us-east-1")))
      .credentialsProvider(
        StaticCredentialsProvider.create(
          AwsBasicCredentials.create(
            env("MARCEL_S3_IT_ACCESS_KEY", "minioadmin"),
            env("MARCEL_S3_IT_SECRET_KEY", "minioadmin")
          )
        )
      )
      .build()

  // keyPrefix isolates this spec's objects from the other IT specs sharing the bucket.
  private val s3logFixture = ResourceSuiteLocalFixture(
    "s3log",
    S3EventLog.owned(
      S3EventLogEnv(
        bucket = bucket,
        region = env("MARCEL_S3_IT_REGION", "us-east-1"),
        endpoint = Some(
          S3EndpointOverride(
            endpoint.getOrElse("http://localhost:9100"),
            Some(
              S3StaticCredentials(
                env("MARCEL_S3_IT_ACCESS_KEY", "minioadmin"),
                env("MARCEL_S3_IT_SECRET_KEY", "minioadmin")
              )
            )
          )
        ),
        segmentReadConcurrency = S3EventLogEnv.DefaultSegmentReadConcurrency,
        lease = S3EventLogConfig()
      ),
      "it-runtime"
    )
  )
  override def munitFixtures = List(s3logFixture)
  private def s3log: S3EventLog = s3logFixture()

  override def beforeAll(): Unit =
    if !munitIgnore then
      IO.blocking {
        try client.createBucket(CreateBucketRequest.builder().bucket(bucket).build()): Unit
        catch
          case _: BucketAlreadyOwnedByYouException => ()
          case _: BucketAlreadyExistsException => ()
      }.unsafeRunSync()(using cats.effect.unsafe.IORuntime.global)
    super.beforeAll()

  override def afterAll(): Unit =
    if !munitIgnore then client.close()
    super.afterAll()

  private val memberDef = EntityDef[Json](
    name = EntityName("member"),
    fields = Map("name" -> FieldDef.Str(required = true))
  )

  private def opts(dbPath: java.nio.file.Path, uuid: String): RuntimeOptions[Unit, Unit, Unit] =
    RuntimeOptions[Unit, Unit, Unit](
      appPublicUrl = AppPublicUrl.forScenarios,
      commandPorts = CommandPortRegistry(()),
      readPolicy = ReadPolicy.denyAll,
      authContextEncoder = Encoder.encodeUnit,
      dbPath = dbPath,
      entities = List(memberDef),
      ports = (),
      appId = Some(uuid),
      s3EventLog = Some(s3log)
    )

  test("a write ships to S3, and a fresh box rebuilds its state from the S3 tail (materialize)"):
    IO(UUID.randomUUID().toString).flatMap { uuid =>
      // `.guarantee` the prefix wipe so MinIO objects never accumulate even if an assert or a boot
      // throws partway (the wipe is no longer a flat for-step that a thrown earlier step would skip).
      val body =
        for
          db1 <- IO(JFiles.createTempFile("s3-runtime-boot-1-", ".db"))
          db2 <- IO(JFiles.createTempFile("s3-runtime-boot-2-", ".db"))
          // Box A: write a member; rt.append returns only after the ship fiber acks S3 durability.
          _ <- Runtime
            .create(opts(db1, uuid))
            .use { rt =>
              rt.append(
                EventDraft.EntityCreated(EntityName("member"), Map("name" -> Json.fromString("A")))
              ).void
            }
          // The write is durable in S3 (not just in db1's local SQLite).
          tail <- s3log.readContiguousTail(uuid)
          // Box B: a DIFFERENT machine — db2 is empty. State must rebuild from the S3 tail, not db2.
          state2 <- Runtime.create(opts(db2, uuid)).use(_.state)
        yield
          assertEquals(tail.size, 1, "the appended event is durable in S3")
          assertEquals(
            state2.getOrElse(EntityName("member"), Map.empty).size,
            1,
            "the fresh box rebuilt the member from the S3 canonical tail (db2 was empty)"
          )
      body.guarantee(s3log.wipePrefix(uuid))
    }
