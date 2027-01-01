package marcel.test

import io.circe.{Codec, Json}
import marcel.async.*
import marcel.codec.*
import marcel.core.*
import marcel.effects.*
import marcel.jobs.*
import marcel.read.*
import marcel.schema.*
import marcel.effects.IdempotentWriteEffect
import marcel.jobs.{JobCtx, JobError, SingleStepJobHandler}
import munit.FunSuite

case class CapturedMailRequested(recipient: String, body: String)
    extends EffectRequested[TestRefusal] derives MarcelCodec

case class PreparedMailRequested(userId: String) extends EffectRequested[TestRefusal]
    derives MarcelCodec
case class PreparedMailV1(recipient: String) derives MarcelCodec
case class PreparedMailV2(recipient: String, locale: String) derives MarcelCodec

case class CapturedCleanupJob(entityId: String) extends JobRequested derives MarcelCodec
case class MaterializedCleanupJob(entityId: String) extends JobRequested derives MarcelCodec
case class LatestCleanupJob(entityId: String) extends JobRequested derives MarcelCodec
case class PreparedCleanup(entityId: String, sourceVersion: Long) derives MarcelCodec

enum PreparedChannel derives MarcelCodec:
  case Email(address: String)
  case Sms(number: String)
  case Disabled
case class DeclarationOrderPrepared(zeta: String, alpha: Int)
enum PreparedOutcome[+A]:
  case Sent(value: A, attempts: Int)
  case Skipped
object PreparedOutcome:
  given Codec[PreparedOutcome[String]] = Codec.AsObject.derived
case class PreparedBatch(
    source: RefTo[PreparedMailV1],
    channel: PreparedChannel,
    outcomes: List[PreparedOutcome[String]],
    locale: Option[String]
) derives MarcelCodec

class AsyncDataSemanticsSpec extends FunSuite:

  test("typed request constructors persist the explicitly selected timing mode"):
    val capturedEffect = EffectRequested.captured[CapturedMailRequested](
      EffectDeliveryMode.ProviderIdempotent
    )
    val materializedEffect = EffectRequested.materialized[PreparedMailRequested, PreparedMailV1](
      EffectDeliveryMode.AtMostOnce
    )
    val capturedJob = JobRequested.captured[CapturedCleanupJob]
    val materializedJob = JobRequested.materialized[MaterializedCleanupJob, PreparedCleanup]()
    val latestJob = JobRequested.latest[LatestCleanupJob]

    assertEquals(capturedEffect.dataMode, EffectDataMode.CapturedAtRequest)
    assertEquals(materializedEffect.dataMode, EffectDataMode.MaterializeOnceAtExecution)
    assertEquals(capturedJob.dataMode, JobDataMode.CapturedAtRequest)
    assertEquals(materializedJob.dataMode, JobDataMode.MaterializeOnceAtExecution)
    assertEquals(latestJob.dataMode, JobDataMode.LatestAtEachAttempt)

    val effectDraft = EffectRequested.toDraft(
      CapturedMailRequested("a@example.com", "stable")
    )(using capturedEffect)
    val jobDraft = JobRequested.runNow(LatestCleanupJob("row-1"))(using latestJob)
    assertEquals(
      effectDraft.asInstanceOf[EventDraft.EffectRequested].dataMode,
      PersistedAsyncDataMode.CapturedAtRequest
    )
    assertEquals(
      jobDraft.asInstanceOf[EventDraft.JobRequested].dataMode,
      PersistedAsyncDataMode.LatestAtEachAttempt
    )

  test("prepared payload migrations are lazy-on-read and leave the stored JSON untouched"):
    val oldMeta = EffectRequested.materialized[PreparedMailRequested, PreparedMailV1](
      EffectDeliveryMode.ProviderIdempotent,
      preparedVersion = 1
    )
    val currentShape = EffectRequested.materialized[PreparedMailRequested, PreparedMailV2](
      EffectDeliveryMode.ProviderIdempotent,
      preparedVersion = 2
    )
    val oldCodec = oldMeta.preparedCodec.get
    val currentCodec = currentShape.preparedCodec.get
    assert(oldCodec.schemaFingerprint.startsWith("prepared-v1:"))
    assertNotEquals(oldCodec.schemaFingerprint, currentCodec.schemaFingerprint)
    val stored = Json.obj("recipient" -> Json.fromString("a@example.com"))
    val migration = PreparedPayloadMigration(
      fromVersion = 1,
      fromSchemaFingerprint = oldCodec.schemaFingerprint,
      toVersion = 2,
      toSchemaFingerprint = currentCodec.schemaFingerprint,
      migrate = json => Right(json.mapObject(_.add("locale", Json.fromString("pt-BR"))))
    )
    val currentMeta = EffectRequested.materialized[PreparedMailRequested, PreparedMailV2](
      EffectDeliveryMode.ProviderIdempotent,
      preparedVersion = 2,
      migrations = List(migration)
    )

    assert(currentMeta.acceptsPersistedDataMode(oldMeta.persistedDataMode))
    assertEquals(
      currentMeta.preparedCodec.get
        .decodeVersioned(1, oldCodec.schemaFingerprint, stored)
        .map(_.asInstanceOf[PreparedMailV2]),
      Right(PreparedMailV2("a@example.com", "pt-BR"))
    )
    assert(
      currentMeta.preparedCodec.get
        .decodeVersioned(1, "prepared-v1:wrong", stored)
        .isLeft
    )
    assertEquals(stored, Json.obj("recipient" -> Json.fromString("a@example.com")))

  test("prepared schema shape recursively includes sealed child payloads"):
    val shape = SchemaFingerprint.compileTimeShapeOf[PreparedChannel]
    assert(shape.contains("address:type:java.lang.String"), shape)
    assert(shape.contains("number:type:java.lang.String"), shape)
    assert(shape.contains("PreparedChannel$.Disabled"), shape)

  test("prepared schema shape canonicalizes product fields by wire key"):
    val shape = SchemaFingerprint.compileTimeShapeOf[DeclarationOrderPrepared]
    assert(shape.indexOf("alpha:") < shape.indexOf("zeta:"), shape)

  test("a prepared type keeps the fingerprint that apps have in their logs"):
    val batch = JobRequested.materialized[MaterializedCleanupJob, PreparedBatch]()
    assertEquals(
      batch.preparedCodec.map(_.schemaFingerprint),
      Some("prepared-v1:f8018ae38cc986f4")
    )

  test("raw async drafts are not constructible from app packages"):
    val errors = compileErrors("""
      package outside
      import marcel.core.*
      import io.circe.Json
      val draft = EventDraft.JobRequested("X", Json.obj(), Nil, 0L)
    """)
    assert(errors.nonEmpty)

  test("latest-job convergence capability can call read ports but no other write"):
    val reads = compileErrors("""
      import marcel.effects.*
      trait ReadPort:
        def read_!()(using ReadEffect): String
      def fromLatest(port: ReadPort)(using ConvergentWriteEffect): String = port.read_!()
    """)
    assertEquals(reads, "")
    val writes = compileErrors("""
      import marcel.effects.*
      trait WritePort:
        def write_!()(using IdempotentWriteEffect): Unit
      def fromLatest(port: WritePort)(using ConvergentWriteEffect): Unit = port.write_!()
    """)
    assert(writes.contains("this call writes"), writes)

  // `canRead` is the pre-flight the worker runs before touching a persisted prepared payload: it
  // answers "is there a migration path from what is on disk to the shape I decode with?" without
  // decoding anything. A false positive would let a worker read a payload it cannot understand.

  private val mailV1Shape = "prepared-v1:mail"
  private val mailV2Shape = "prepared-v2:mail"
  private val mailV3Shape = "prepared-v3:mail"

  private def bridge(
      fromVersion: Int,
      fromShape: String,
      toVersion: Int,
      toShape: String
  ): PreparedPayloadMigration =
    PreparedPayloadMigration(fromVersion, fromShape, toVersion, toShape, migrate = Right(_))

  private def mailCodec(
      version: Int,
      shape: String,
      migrations: List[PreparedPayloadMigration] = Nil
  ): PreparedCodec =
    PreparedCodec[PreparedMailV2](version, shape, migrations)

  test("canRead accepts a payload already stored in the current version and shape"):
    assertEquals(mailCodec(2, mailV2Shape).canRead(2, mailV2Shape), true)

  test("canRead refuses a payload whose schema shape drifted at the same version"):
    assertEquals(mailCodec(2, mailV2Shape).canRead(2, "prepared-v2:other"), false)

  test("canRead refuses an older version with no declared migration"):
    assertEquals(mailCodec(2, mailV2Shape).canRead(1, mailV1Shape), false)

  test("canRead accepts an older version bridged by one declared migration"):
    val codec = mailCodec(2, mailV2Shape, List(bridge(1, mailV1Shape, 2, mailV2Shape)))
    assertEquals(codec.canRead(1, mailV1Shape), true)

  test("canRead follows a multi-step migration chain to the current shape"):
    val codec = mailCodec(
      3,
      mailV3Shape,
      List(bridge(1, mailV1Shape, 2, mailV2Shape), bridge(2, mailV2Shape, 3, mailV3Shape))
    )
    assertEquals(codec.canRead(1, mailV1Shape), true)
    assertEquals(codec.canRead(2, mailV2Shape), true)

  test("canRead refuses a chain that stops short of the current shape"):
    val codec = mailCodec(3, mailV3Shape, List(bridge(1, mailV1Shape, 2, mailV2Shape)))
    assertEquals(codec.canRead(1, mailV1Shape), false)

  test("canRead refuses a migration source whose stored shape does not match the declaration"):
    val codec = mailCodec(2, mailV2Shape, List(bridge(1, mailV1Shape, 2, mailV2Shape)))
    assertEquals(codec.canRead(1, "prepared-v1:renamed"), false)

  test("canRead refuses a payload stored under a version newer than the codec's own"):
    assertEquals(mailCodec(1, mailV1Shape).canRead(2, mailV2Shape), false)

  test("PreparedCodec rejects two migrations sharing the same source version and shape"):
    val error = intercept[IllegalArgumentException] {
      mailCodec(
        3,
        mailV3Shape,
        List(bridge(1, mailV1Shape, 2, mailV2Shape), bridge(1, mailV1Shape, 3, mailV3Shape))
      )
    }
    assert(error.getMessage.contains("unique version/schema source"), error.getMessage)

  test("PreparedCodec rejects a migration that does not move the version forward"):
    intercept[IllegalArgumentException] {
      mailCodec(2, mailV2Shape, List(bridge(2, mailV2Shape, 2, mailV2Shape)))
    }

  test("PreparedCodec rejects a migration with a blank schema shape"):
    intercept[IllegalArgumentException] {
      mailCodec(2, mailV2Shape, List(bridge(1, "  ", 2, mailV2Shape)))
    }

  test("PreparedCodec rejects a non-positive prepared version"):
    val error = intercept[IllegalArgumentException] { mailCodec(0, mailV2Shape) }
    assert(error.getMessage.contains("preparedVersion must be positive"), error.getMessage)

  test("every built-in job type is pinned to BuiltInJob semantics"):
    BuiltInJobTypes.All.foreach { jobType =>
      val handler = new SingleStepJobHandler[Any, Unit, Json](jobType):
        def handle(job: Json, ctx: JobCtx, ports: Unit)(using
            db: TypedDb[Any],
            cap: IdempotentWriteEffect
        ): Either[JobError, List[EventDraft]] = Right(Nil)
      assertEquals(handler.dataMode, PersistedAsyncDataMode.BuiltInJob, jobType)
    }

  test("a built-in job's data mode keeps its persisted tag"):
    import io.circe.syntax.*
    val persisted = Json.obj("FrameworkCarrier" -> Json.obj())
    assertEquals((PersistedAsyncDataMode.BuiltInJob: PersistedAsyncDataMode).asJson, persisted)
    assertEquals(persisted.as[PersistedAsyncDataMode], Right(PersistedAsyncDataMode.BuiltInJob))
    val captured: PersistedAsyncDataMode = PersistedAsyncDataMode.CapturedAtRequest
    assertEquals(captured.asJson.as[PersistedAsyncDataMode], Right(captured))
