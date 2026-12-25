package marcel.test

import java.time.{Instant, LocalTime, YearMonth}

import io.circe.Json
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.forms.*
import marcel.read.*
import marcel.write.*
import munit.FunSuite

class TemporalEntityFieldSpec extends FunSuite:

  @uniqueKeys("opensAt")
  @uniqueKeys("month")
  final case class Schedule(
      id: RefTo[Schedule],
      createdAt: Instant,
      updatedAt: Instant,
      opensAt: LocalTime,
      closesAt: Option[LocalTime],
      month: YearMonth,
      previousMonth: Option[YearMonth]
  ) extends Entity[Schedule] derives MarcelCodec, MarcelEntity

  private given entityDef: EntityDef[Schedule] = MarcelEntity.of[Schedule]
  private val entityDefinitions: Map[EntityName, EntityDef[?]] = Map(entityDef.name -> entityDef)

  private def createdEvent(ref: String, data: Map[String, Json]): Event =
    Event.EntityCreated(
      EventEnvelope(
        id = EventId(ref),
        t = Instant.ofEpochMilli(10L),
        txn = TxnId("txn"),
        causation = None
      ),
      entityDef.name,
      Ref(ref),
      data,
      Version(1)
    )

  // Keep these fixture literals independent of the encoder under test.
  private val persistedUnderJsonFallback: Map[String, Json] = Map(
    "opensAt" -> Json.fromString("09:30:00"),
    "closesAt" -> Json.fromString("18:15:45.123456789"),
    "month" -> Json.fromString("2026-05"),
    "previousMonth" -> Json.Null
  )

  private def stateWith(ref: String, data: Map[String, Json]): RawDb =
    Projection.applyEvent(Map.empty, createdEvent(ref, data), entityDefinitions)

  private def uniquenessConflict(field: String, result: Either[OperationError, Unit]): Unit =
    result match
      case Left(OperationError.Conflict(conflictField, code, _, _)) =>
        assertEquals(conflictField, Some(field))
        assertEquals(code, FrameworkErrors.UniquenessViolation)
      case other => fail(s"expected a uniqueness conflict on $field, got $other")

  test("LocalTime and YearMonth entity fields map to strings with their format constraint"):
    assertEquals(entityDef.fields("opensAt"), FieldDef.Str(required = true, default = None))
    assertEquals(entityDef.fields("closesAt"), FieldDef.Str(required = false, default = None))
    assertEquals(entityDef.fields("month"), FieldDef.Str(required = true, default = None))
    assertEquals(entityDef.fields("previousMonth"), FieldDef.Str(required = false, default = None))
    assertEquals(entityDef.fieldConstraints("opensAt"), List(FieldConstraint.LocalTime))
    assertEquals(entityDef.fieldConstraints("closesAt"), List(FieldConstraint.LocalTime))
    assertEquals(entityDef.fieldConstraints("month"), List(FieldConstraint.YearMonth))
    assertEquals(entityDef.fieldConstraints("previousMonth"), List(FieldConstraint.YearMonth))

  test("the entity codec still writes the form persisted under the Json fallback"):
    val schedule = Schedule(
      id = RefTo[Schedule]("schedule-1"),
      createdAt = Instant.ofEpochMilli(10L),
      updatedAt = Instant.ofEpochMilli(10L),
      opensAt = LocalTime.of(9, 30),
      closesAt = Some(LocalTime.of(18, 15, 45, 123456789)),
      month = YearMonth.of(2026, 5),
      previousMonth = None
    )
    val encoded = entityDef.encoder(schedule).hcursor
    persistedUnderJsonFallback.foreach { (field, persisted) =>
      assertEquals(encoded.downField(field).focus, Some(persisted), field)
    }

  test("a record persisted under the Json fallback passes the writer and replays typed"):
    val event = createdEvent("schedule-1", persistedUnderJsonFallback)
    assertEquals(
      Writer.validateBatch(entityDefinitions, TypedDb.detached(Map.empty), List(event)),
      Right(())
    )
    val state = Projection.applyEvent(Map.empty, event, entityDefinitions)
    val replayed = TypedDb.detached[Any](state).view[Schedule].find(RefTo[Schedule]("schedule-1"))
    assertEquals(replayed.map(_.opensAt), Some(LocalTime.of(9, 30)))
    assertEquals(replayed.flatMap(_.closesAt), Some(LocalTime.of(18, 15, 45, 123456789)))
    assertEquals(replayed.map(_.month), Some(YearMonth.of(2026, 5)))
    assertEquals(replayed.flatMap(_.previousMonth), None)

  test("the writer rejects a time or month the entity codec cannot decode"):
    def rejection(field: String, raw: String): Either[WriterError, Unit] =
      Writer.validateBatch(
        entityDefinitions,
        TypedDb.detached(Map.empty),
        List(
          createdEvent(
            "schedule-1",
            persistedUnderJsonFallback.updated(field, Json.fromString(raw))
          )
        )
      )
    assertEquals(
      rejection("opensAt", "9:30"),
      Left(
        WriterError.ValidationFailed(ValidationError.Field("opensAt", ValidationCode.TypeMismatch))
      )
    )
    val invalidMonth =
      Left(
        WriterError.ValidationFailed(ValidationError.Field("month", ValidationCode.InvalidMonth))
      )
    assertEquals(rejection("month", "2026-13"), invalidMonth)
    assertEquals(rejection("month", " 2026-05"), invalidMonth)

  test("unique time and month keys collide across spellings of one value"):
    val existing = stateWith("schedule-1", persistedUnderJsonFallback)
    val sameTime = persistedUnderJsonFallback ++ Map(
      "opensAt" -> Json.fromString("09:30"),
      "month" -> Json.fromString("2026-06")
    )
    val sameMonth = persistedUnderJsonFallback ++ Map(
      "opensAt" -> Json.fromString("10:00:00"),
      "month" -> Json.fromString("+02026-05")
    )
    uniquenessConflict(
      "opensAt",
      Uniqueness.validate(entityDefinitions, existing, List(createdEvent("schedule-2", sameTime)))
    )
    uniquenessConflict(
      "month",
      Uniqueness.validate(entityDefinitions, existing, List(createdEvent("schedule-2", sameMonth)))
    )
    val replayed = Projection.applyEvent(
      existing,
      createdEvent("schedule-2", sameTime),
      entityDefinitions
    )
    uniquenessConflict("opensAt", Uniqueness.validateState(entityDefinitions, replayed))

  test("unique time and month keys accept distinct values"):
    val existing = stateWith("schedule-1", persistedUnderJsonFallback)
    val distinct = persistedUnderJsonFallback ++ Map(
      "opensAt" -> Json.fromString("09:30:01"),
      "month" -> Json.fromString("2026-06")
    )
    assertEquals(
      Uniqueness.validate(entityDefinitions, existing, List(createdEvent("schedule-2", distinct))),
      Right(())
    )

  test("the boot schema self-check decodes its time and month samples with the entity codec"):
    assertEquals(EntitySchemaCheck.check(List(entityDef)), Nil)
