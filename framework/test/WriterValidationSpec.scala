package marcel.test

import java.time.Instant

import io.circe.Json
import marcel.async.*
import marcel.core.*
import marcel.effects.*
import marcel.forms.*
import marcel.jobs.*
import marcel.read.*
import marcel.values.*
import marcel.write.*
import marcel.core.WriterError.TypeMismatchReason
import munit.FunSuite
import marcel.i18n.TestMessages

class WriterValidationSpec extends FunSuite:

  private def eventEnvelope(id: String): EventEnvelope =
    EventEnvelope(id = EventId(id), t = Instant.EPOCH, txn = TxnId("txn"), causation = None)

  private def created(
      entity: String,
      ref: String,
      data: Map[String, Json],
      version: Int = 1
  ): Event =
    Event.EntityCreated(eventEnvelope(ref), EntityName(entity), Ref(ref), data, Version(version))

  private def updated(
      entity: String,
      ref: String,
      data: Map[String, Json],
      version: Int = 1
  ): Event =
    Event.FieldUpdated(
      eventEnvelope("u-" + ref),
      EntityName(entity),
      Ref(ref),
      data,
      Version(version)
    )

  private def deleted(entity: String, ref: String): Event =
    Event.EntityDeleted(eventEnvelope("d-" + ref), EntityName(entity), Ref(ref), Version(1))

  private def assertValidatesOk(
      defs: Map[EntityName, EntityDef[?]],
      state: RawDb,
      events: List[Event]
  ): Unit =
    Writer.validateBatch(defs, TypedDb.detached(state), events) match
      case Right(()) => ()
      case Left(err) => fail(s"expected validation OK, got: $err")

  private def assertFailsWith[E <: WriterError](
      defs: Map[EntityName, EntityDef[?]],
      state: RawDb,
      events: List[Event]
  )(implicit tag: scala.reflect.ClassTag[E]): Unit =
    val _ = expectFailsWith[E](defs, state, events)

  private def expectFailsWith[E <: WriterError](
      defs: Map[EntityName, EntityDef[?]],
      state: RawDb,
      events: List[Event]
  )(implicit tag: scala.reflect.ClassTag[E]): E =
    Writer.validateBatch(defs, TypedDb.detached(state), events) match
      case Right(()) => fail(s"expected ${tag.runtimeClass.getSimpleName}, got Right(())")
      case Left(err: E) => err
      case Left(other) =>
        fail(
          s"expected ${tag.runtimeClass.getSimpleName}, got ${other.getClass.getSimpleName}: ${other.message}"
        )

  private def assertFailsWithCode(
      defs: Map[EntityName, EntityDef[?]],
      state: RawDb,
      events: List[Event],
      expectedCode: String
  ): Unit =
    Writer.validateBatch(defs, TypedDb.detached(state), events) match
      case Right(()) => fail(s"expected code=$expectedCode, got Right(())")
      case Left(err) =>
        assertEquals(err.code, expectedCode, s"wrong error code: ${err.message}")

  // Per-FieldDef type checking

  private def withSingleField(name: String, fd: FieldDef): EntityDef[Json] =
    EntityDef[Json](name = EntityName("e"), fields = Map(name -> fd))

  test("Str: rejects number/bool, accepts string") {
    val defs = Map(EntityName("e") -> withSingleField("s", FieldDef.Str(required = true)))
    assertValidatesOk(defs, Map.empty, List(created("e", "1", Map("s" -> Json.fromString("ok")))))
    assertFailsWith[WriterError.TypeMismatch](
      defs,
      Map.empty,
      List(created("e", "1", Map("s" -> Json.fromInt(1))))
    )
    assertFailsWith[WriterError.TypeMismatch](
      defs,
      Map.empty,
      List(created("e", "1", Map("s" -> Json.True)))
    )
  }

  test("File: accepts a normalized relative key, rejects any other value") {
    val defs = Map(EntityName("e") -> withSingleField("f", FieldDef.File(required = true)))
    assertValidatesOk(
      defs,
      Map.empty,
      List(created("e", "1", Map("f" -> Json.fromString("avatars/a.png"))))
    )
    List(Json.fromString("avatars/../a.png"), Json.fromString("/a.png"), Json.fromInt(1)).foreach {
      value =>
        val error =
          expectFailsWith[WriterError.TypeMismatch](
            defs,
            Map.empty,
            List(created("e", "1", Map("f" -> value)))
          )
        assertEquals(error, WriterError.TypeMismatch("f", TypeMismatchReason.StoredFileKey))
    }
  }

  test("Num: rejects string/bool, accepts numeric") {
    val defs = Map(
      EntityName("e") -> withSingleField(
        "n",
        FieldDef.Num(required = true, kind = NumberKind.Decimal)
      )
    )
    assertValidatesOk(defs, Map.empty, List(created("e", "1", Map("n" -> Json.fromInt(42)))))
    assertValidatesOk(
      defs,
      Map.empty,
      List(created("e", "1", Map("n" -> Json.fromDoubleOrNull(1.5))))
    )
    assertFailsWith[WriterError.TypeMismatch](
      defs,
      Map.empty,
      List(created("e", "1", Map("n" -> Json.fromString("42"))))
    )
    assertFailsWith[WriterError.TypeMismatch](
      defs,
      Map.empty,
      List(created("e", "1", Map("n" -> Json.True)))
    )
  }

  test("Num: an integer field rejects a fraction with the whole-number code") {
    val defs = Map(
      EntityName("e") -> withSingleField(
        "n",
        FieldDef.Num(required = true, kind = NumberKind.Integer)
      )
    )
    assertValidatesOk(defs, Map.empty, List(created("e", "1", Map("n" -> Json.fromInt(42)))))
    assertEquals(
      expectFailsWith[WriterError.ValidationFailed](
        defs,
        Map.empty,
        List(created("e", "1", Map("n" -> Json.fromDoubleOrNull(1.5))))
      ),
      WriterError.ValidationFailed(ValidationError.Field("n", ValidationCode.MustBeWholeNumber))
    )
  }

  test("Bool: rejects number/string, accepts boolean") {
    val defs = Map(EntityName("e") -> withSingleField("b", FieldDef.Bool(required = true)))
    assertValidatesOk(defs, Map.empty, List(created("e", "1", Map("b" -> Json.False))))
    assertFailsWith[WriterError.TypeMismatch](
      defs,
      Map.empty,
      List(created("e", "1", Map("b" -> Json.fromInt(0))))
    )
    assertFailsWith[WriterError.TypeMismatch](
      defs,
      Map.empty,
      List(created("e", "1", Map("b" -> Json.fromString("true"))))
    )
  }

  test("DateOnly: only YYYY-MM-DD strings; rejects others") {
    val defs = Map(EntityName("e") -> withSingleField("d", FieldDef.DateOnly(required = true)))
    assertValidatesOk(
      defs,
      Map.empty,
      List(created("e", "1", Map("d" -> Json.fromString("2026-04-29"))))
    )
    assertFailsWith[WriterError.TypeMismatch](
      defs,
      Map.empty,
      List(created("e", "1", Map("d" -> Json.fromString("26-4-1"))))
    )
    assertFailsWith[WriterError.TypeMismatch](
      defs,
      Map.empty,
      List(created("e", "1", Map("d" -> Json.fromString(""))))
    )
    assertFailsWith[WriterError.TypeMismatch](
      defs,
      Map.empty,
      List(created("e", "1", Map("d" -> Json.fromInt(20260429))))
    )
  }

  test("DateOnly: regex shape is not enough — calendar validity is enforced") {
    val defs = Map(EntityName("e") -> withSingleField("d", FieldDef.DateOnly(required = true)))
    def event(s: String) = List(created("e", "1", Map("d" -> Json.fromString(s))))

    // Shape-valid garbage that the old regex-only check let through.
    assertFailsWith[WriterError.TypeMismatch](defs, Map.empty, event("2026-99-99"))
    assertFailsWith[WriterError.TypeMismatch](defs, Map.empty, event("2026-13-01"))
    assertFailsWith[WriterError.TypeMismatch](defs, Map.empty, event("2026-00-10"))
    assertFailsWith[WriterError.TypeMismatch](defs, Map.empty, event("2026-04-31"))
    assertFailsWith[WriterError.TypeMismatch](defs, Map.empty, event("2026-04-00"))
    assertFailsWith[WriterError.TypeMismatch](defs, Map.empty, event("2026-02-30"))

    // Leap-year rules: Feb 29 only on leap years; century years need divisibility by 400.
    assertValidatesOk(defs, Map.empty, event("2024-02-29"))
    assertFailsWith[WriterError.TypeMismatch](defs, Map.empty, event("2023-02-29"))
    assertValidatesOk(defs, Map.empty, event("2000-02-29"))
    assertFailsWith[WriterError.TypeMismatch](defs, Map.empty, event("1900-02-29"))

    // Month boundaries that ARE valid.
    assertValidatesOk(defs, Map.empty, event("2026-12-31"))
    assertValidatesOk(defs, Map.empty, event("2026-01-01"))
  }

  test("DateTime: long ms only; rejects string and decimal-only doubles") {
    val defs = Map(EntityName("e") -> withSingleField("dt", FieldDef.DateTime(required = true)))
    assertValidatesOk(
      defs,
      Map.empty,
      List(created("e", "1", Map("dt" -> Json.fromLong(1714000000000L))))
    )
    assertFailsWith[WriterError.TypeMismatch](
      defs,
      Map.empty,
      List(created("e", "1", Map("dt" -> Json.fromString("now"))))
    )
    assertFailsWith[WriterError.TypeMismatch](
      defs,
      Map.empty,
      List(created("e", "1", Map("dt" -> Json.fromDoubleOrNull(1.5))))
    )
  }

  test("DateTime: range sanity — rejects epoch seconds, micros, and out-of-range millis") {
    val defs = Map(EntityName("e") -> withSingleField("dt", FieldDef.DateTime(required = true)))
    def event(ms: Long) = List(created("e", "1", Map("dt" -> Json.fromLong(ms))))

    // Epoch SECONDS where millis were expected (2024 in seconds decodes to Jan 1970 in ms).
    assertFailsWith[WriterError.TypeMismatch](defs, Map.empty, event(1718000000L))
    // 0 sits in the same suspicion window (sentinel/uninitialized garbage).
    assertFailsWith[WriterError.TypeMismatch](defs, Map.empty, event(0L))
    // Epoch MICROS where millis were expected (year ~56000).
    assertFailsWith[WriterError.TypeMismatch](defs, Map.empty, event(1714000000000000L))
    assertFailsWith[WriterError.TypeMismatch](defs, Map.empty, event(-2208988800001L))
    assertFailsWith[WriterError.TypeMismatch](defs, Map.empty, event(7258118400001L))

    // Legitimate instants pass: today-ish, the bounds themselves, and pre-1970 (negative ms).
    assertValidatesOk(defs, Map.empty, event(1714000000000L))
    assertValidatesOk(defs, Map.empty, event(-2208988800000L)) // 1900-01-01
    assertValidatesOk(defs, Map.empty, event(7258118400000L)) // 2200-01-01
    assertValidatesOk(defs, Map.empty, event(-1000000000000L)) // ~1938
  }

  test("Money: long cents only; rejects string") {
    val defs = Map(
      EntityName("e") -> withSingleField("m", FieldDef.Money(required = true, currency = "USD"))
    )
    assertValidatesOk(defs, Map.empty, List(created("e", "1", Map("m" -> Json.fromLong(1999L)))))
    assertFailsWith[WriterError.TypeMismatch](
      defs,
      Map.empty,
      List(created("e", "1", Map("m" -> Json.fromString("19.99"))))
    )
  }

  test("Duration: whole milliseconds only; rejects fractions and strings") {
    val defs = Map(EntityName("e") -> withSingleField("d", FieldDef.Duration(required = true)))
    def event(value: Json) = List(created("e", "1", Map("d" -> value)))
    assertValidatesOk(defs, Map.empty, event(Json.fromLong(5_400_000L)))
    assertFailsWith[WriterError.TypeMismatch](defs, Map.empty, event(Json.fromDoubleOrNull(1.5)))
    assertFailsWith[WriterError.TypeMismatch](defs, Map.empty, event(Json.fromString("90")))
  }

  test("Money: magnitude sanity — rejects amounts beyond 1e15 cents") {
    val defs = Map(
      EntityName("e") -> withSingleField("m", FieldDef.Money(required = true, currency = "USD"))
    )
    def event(cents: Long) = List(created("e", "1", Map("m" -> Json.fromLong(cents))))

    // Float-multiplication corruption / micro-unit mixups.
    assertFailsWith[WriterError.TypeMismatch](defs, Map.empty, event(1000000000000001L))
    assertFailsWith[WriterError.TypeMismatch](defs, Map.empty, event(-1000000000000001L))
    assertFailsWith[WriterError.TypeMismatch](defs, Map.empty, event(Long.MaxValue))
    assertFailsWith[WriterError.TypeMismatch](defs, Map.empty, event(Long.MinValue))

    // Bounds themselves and ordinary amounts (including negative: refunds, adjustments) pass.
    assertValidatesOk(defs, Map.empty, event(1000000000000000L))
    assertValidatesOk(defs, Map.empty, event(-1000000000000000L))
    assertValidatesOk(defs, Map.empty, event(-1999L))
    assertValidatesOk(defs, Map.empty, event(0L))
  }

  test("interval fields accept their wire shape and name the failing interval rule") {
    def rejection(fieldDef: FieldDef, value: Json): WriterError =
      val defs = Map(EntityName("e") -> withSingleField("span", fieldDef))
      expectFailsWith[WriterError.ValidationFailed](
        defs,
        Map.empty,
        List(created("e", "1", Map("span" -> value)))
      )
    def interval(start: Json, end: Json) = Json.obj("start" -> start, "end" -> end)
    val accepted = List(
      FieldDef.DateTimeInterval(required = true) ->
        interval(Json.fromLong(1777896000000L), Json.fromLong(1777899600000L)),
      FieldDef.DateInterval(required = true, IntervalEnd.Exclusive) ->
        interval(Json.fromString("2026-11-01"), Json.fromString("2026-11-04")),
      FieldDef.MonthInterval(required = true, IntervalEnd.Exclusive) ->
        interval(Json.fromString("2026-01"), Json.fromString("2026-04")),
      FieldDef.TimeOfDayInterval(required = true) ->
        interval(Json.fromString("22:00"), Json.fromString("02:00"))
    )
    accepted.foreach { (fieldDef, value) =>
      val defs = Map(EntityName("e") -> withSingleField("span", fieldDef))
      assertValidatesOk(defs, Map.empty, List(created("e", "1", Map("span" -> value))))
    }

    assertEquals(
      rejection(
        FieldDef.DateInterval(required = true, IntervalEnd.Exclusive),
        interval(Json.fromString("2026-11-04"), Json.fromString("2026-11-01"))
      ),
      WriterError.ValidationFailed(
        ValidationError.Field("span", ValidationCode.IntervalEndNotAfterStart)
      )
    )
    assertEquals(
      rejection(
        FieldDef.DateTimeInterval(required = true),
        interval(Json.fromLong(1777896000000L), Json.fromLong(1777896000000L))
      ),
      WriterError.ValidationFailed(
        ValidationError.Field("span", ValidationCode.IntervalEndNotAfterStart)
      )
    )
    assertEquals(
      rejection(
        FieldDef.TimeOfDayInterval(required = false),
        interval(Json.fromString("09:00"), Json.fromString("09:00"))
      ),
      WriterError.ValidationFailed(
        ValidationError.Field("span", ValidationCode.TimeOfDayIntervalEmpty)
      )
    )
    assertEquals(
      rejection(
        FieldDef.MonthInterval(required = true, IntervalEnd.Exclusive),
        Json.fromString("2026-01/2026-04")
      ),
      WriterError.ValidationFailed(ValidationError.Field("span", ValidationCode.InvalidInterval))
    )
    assertEquals(
      rejection(
        FieldDef.MonthInterval(required = true, IntervalEnd.Exclusive),
        interval(Json.fromString("2026-13"), Json.fromString("2027-01"))
      ),
      WriterError.ValidationFailed(ValidationError.Field("span", ValidationCode.InvalidInterval))
    )
  }

  test("interval endpoints get the same sanity checks as date and date-time fields") {
    def mismatch(fieldDef: FieldDef, start: Json, end: Json): WriterError =
      val defs = Map(EntityName("e") -> withSingleField("span", fieldDef))
      expectFailsWith[WriterError.TypeMismatch](
        defs,
        Map.empty,
        List(created("e", "1", Map("span" -> Json.obj("start" -> start, "end" -> end))))
      )

    assertEquals(
      mismatch(
        FieldDef.DateTimeInterval(required = true),
        Json.fromLong(1777896000L),
        Json.fromLong(1777899600L)
      ),
      WriterError.TypeMismatch("span", TypeMismatchReason.EpochMillisLooksLikeSeconds(1777896000L))
    )
    assertEquals(
      mismatch(
        FieldDef.DateTimeInterval(required = true),
        Json.fromLong(1777896000000L),
        Json.fromLong(9000000000000L)
      ),
      WriterError.TypeMismatch("span", TypeMismatchReason.EpochMillisOutOfRange(9000000000000L))
    )
    assertEquals(
      mismatch(
        FieldDef.DateInterval(required = true, IntervalEnd.Exclusive),
        Json.fromString("2026-11-01"),
        Json.fromString("+12345-01-01")
      ),
      WriterError.TypeMismatch("span", TypeMismatchReason.CalendarDate)
    )
  }

  test("Enum: only values from the list") {
    val defs = Map(
      EntityName("e") -> withSingleField(
        "status",
        FieldDef.Enum(required = true, enumName = EnumName("Letter"), values = List("a", "b", "c"))
      )
    )
    assertValidatesOk(
      defs,
      Map.empty,
      List(created("e", "1", Map("status" -> Json.fromString("a"))))
    )
    assertFailsWith[WriterError.InvalidEnumValue](
      defs,
      Map.empty,
      List(created("e", "1", Map("status" -> Json.fromString("d"))))
    )
    assertFailsWith[WriterError.InvalidEnumValue](
      defs,
      Map.empty,
      List(created("e", "1", Map("status" -> Json.fromInt(0))))
    )
  }

  test("Ref: missing target -> RefNotFound; existing target ok") {
    val defs = Map(
      EntityName("post") -> EntityDef[Json](
        name = EntityName("post"),
        fields = Map("author" -> FieldDef.Ref(required = true, entity = EntityName("user")))
      ),
      EntityName("user") -> EntityDef[Json](name = EntityName("user"), fields = Map.empty)
    )

    val emptyState: RawDb = Map.empty
    assertFailsWith[WriterError.RefNotFound](
      defs,
      emptyState,
      List(created("post", "p1", Map("author" -> Json.fromString("u-missing"))))
    )

    val withUser: RawDb = Map(EntityName("user") -> Map(Ref("u1") -> Map.empty))
    assertValidatesOk(
      defs,
      withUser,
      List(created("post", "p1", Map("author" -> Json.fromString("u1"))))
    )
  }

  test("Ref: non-string value rejected as TypeMismatch, not RefNotFound") {
    val defs = Map(
      EntityName("post") -> EntityDef[Json](
        name = EntityName("post"),
        fields = Map("author" -> FieldDef.Ref(required = true, entity = EntityName("user")))
      ),
      EntityName("user") -> EntityDef[Json](name = EntityName("user"), fields = Map.empty)
    )
    assertFailsWith[WriterError.TypeMismatch](
      defs,
      Map.empty,
      List(created("post", "p1", Map("author" -> Json.fromInt(7))))
    )
  }

  // Per event-kind validation

  test("EntityCreated: required field missing without default -> RequiredFieldMissing") {
    val defs = Map(
      EntityName("e") -> EntityDef[Json](
        name = EntityName("e"),
        fields = Map(
          "name" -> FieldDef.Str(required = true),
          "tag" -> FieldDef.Str(required = false)
        )
      )
    )
    assertFailsWith[WriterError.RequiredFieldMissing](
      defs,
      Map.empty,
      List(created("e", "1", Map("tag" -> Json.fromString("x"))))
    )
  }

  test("EntityCreated: required WITH default treated as satisfied even when omitted") {
    val defs = Map(
      EntityName("e") -> EntityDef[Json](
        name = EntityName("e"),
        fields = Map("color" -> FieldDef.Str(required = true, default = Some("blue")))
      )
    )
    assertValidatesOk(defs, Map.empty, List(created("e", "1", Map.empty)))
  }

  test("EntityCreated: unknown field -> UnknownField") {
    val defs =
      Map(
        EntityName("e") -> EntityDef[Json](
          name = EntityName("e"),
          fields = Map("name" -> FieldDef.Str(required = true))
        )
      )
    val err = expectFailsWith[WriterError.UnknownField](
      defs,
      Map.empty,
      List(created("e", "1", Map("name" -> Json.fromString("ok"), "extra" -> Json.True)))
    )
    assert(
      err.message.contains("extra"),
      s"error should mention the unknown field: ${err.message}"
    )
  }

  test("EntityCreated: ref already exists -> RefAlreadyExists (no silent replace)") {
    val defs = Map(
      EntityName("e") -> EntityDef[Json](
        name = EntityName("e"),
        fields = Map("name" -> FieldDef.Str(required = true))
      )
    )
    val withRow: RawDb =
      Map(EntityName("e") -> Map(Ref("r1") -> Map("name" -> Json.fromString("original"))))
    assertFailsWith[WriterError.RefAlreadyExists](
      defs,
      withRow,
      List(created("e", "r1", Map("name" -> Json.fromString("replacement"))))
    )
    // Same ref in another entity is fine — existence is per (entity, ref).
    assertValidatesOk(
      defs,
      Map(EntityName("other") -> Map(Ref("r1") -> Map.empty)),
      List(created("e", "r1", Map("name" -> Json.fromString("fresh"))))
    )
  }

  test("EntityCreated: create twice at the same ref within a batch -> RefAlreadyExists") {
    val defs = Map(
      EntityName("e") -> EntityDef[Json](
        name = EntityName("e"),
        fields = Map("name" -> FieldDef.Str(required = true))
      )
    )
    val batch = List(
      created("e", "r1", Map("name" -> Json.fromString("first"))),
      created("e", "r1", Map("name" -> Json.fromString("second")))
    )
    assertFailsWith[WriterError.RefAlreadyExists](defs, Map.empty, batch)
  }

  test("EntityCreated: unknown entity -> UnknownEntity") {
    assertFailsWith[WriterError.UnknownEntity](
      Map.empty,
      Map.empty,
      List(created("ghost", "1", Map.empty))
    )
  }

  test("FieldUpdated: ref nonexistent -> MissingRef; required-missing OK (partial)") {
    val defs = Map(
      EntityName("e") -> EntityDef[Json](
        name = EntityName("e"),
        fields = Map(
          "name" -> FieldDef.Str(required = true),
          "tag" -> FieldDef.Str(required = false)
        )
      )
    )

    val empty: RawDb = Map.empty
    assertFailsWith[WriterError.MissingRef](
      defs,
      empty,
      List(updated("e", "ghost", Map("tag" -> Json.fromString("x"))))
    )

    val withRow: RawDb =
      Map(EntityName("e") -> Map(Ref("r1") -> Map("name" -> Json.fromString("hi"))))
    assertValidatesOk(defs, withRow, List(updated("e", "r1", Map("tag" -> Json.fromString("x")))))
  }

  test("EntityDeleted: ref nonexistent -> MissingRef") {
    val defs = Map(EntityName("e") -> EntityDef[Json](name = EntityName("e"), fields = Map.empty))
    assertFailsWith[WriterError.MissingRef](defs, Map.empty, List(deleted("e", "ghost")))
  }

  test("EntityDeleted: unknown entity -> UnknownEntity") {
    assertFailsWith[WriterError.UnknownEntity](Map.empty, Map.empty, List(deleted("ghost", "1")))
  }

  test("audit-only event kinds pass through the public batch validator") {
    val events = List(
      Event.CommandInvoked(
        eventEnvelope("command-invoked"),
        CommandName("CreateBooking"),
        Map.empty,
        None,
        ClientReqId("request-1")
      ),
      Event.CommandRejected(
        eventEnvelope("command-rejected"),
        CommandName("CreateBooking"),
        Map.empty,
        None,
        List(
          OperationError.Form(
            "INVALID_BOOKING",
            TestMessages.text("invalid booking")
          )
        ),
        ClientReqId("request-2")
      ),
      Event.AppEventProduced(
        eventEnvelope("app-event"),
        "BookingCreated",
        Json.obj(),
        Nil
      )
    )

    assertEquals(
      Writer.validateBatchErrors(Map.empty, TypedDb.detached(Map.empty), events),
      Right(())
    )
  }

  test("effect requests enforce data and delivery contracts through the public validator") {
    def requested(
        id: String,
        deliveryMode: EffectDeliveryMode,
        providerIdempotencyKey: Option[String],
        dataMode: PersistedAsyncDataMode
    ): Event.EffectRequested =
      Event.EffectRequested(
        eventEnvelope(s"effect-requested-$id"),
        RefTo[TrackedEffect](id),
        "SendBookingConfirmation",
        deliveryMode,
        providerIdempotencyKey,
        Json.obj(),
        Nil,
        JobPrincipal.unprivilegedSystem,
        dataMode
      )

    val capturedProviderRequest = requested(
      "provider-captured",
      EffectDeliveryMode.ProviderIdempotent,
      Some("provider-captured"),
      PersistedAsyncDataMode.CapturedAtRequest
    )
    val materializedAtMostOnceRequest = requested(
      "at-most-once-materialized",
      EffectDeliveryMode.AtMostOnce,
      None,
      PersistedAsyncDataMode.MaterializeOnceAtExecution(1, "booking-confirmation-v1")
    )
    assertValidatesOk(Map.empty, Map.empty, List(capturedProviderRequest))
    assertValidatesOk(Map.empty, Map.empty, List(materializedAtMostOnceRequest))

    List(
      requested(
        "invalid-materialized",
        EffectDeliveryMode.AtMostOnce,
        None,
        PersistedAsyncDataMode.MaterializeOnceAtExecution(0, "")
      ),
      requested(
        "invalid-data-mode",
        EffectDeliveryMode.AtMostOnce,
        None,
        PersistedAsyncDataMode.LatestAtEachAttempt
      ),
      requested(
        "missing-provider-key",
        EffectDeliveryMode.ProviderIdempotent,
        None,
        PersistedAsyncDataMode.CapturedAtRequest
      ),
      requested(
        "unexpected-at-most-once-key",
        EffectDeliveryMode.AtMostOnce,
        Some("unexpected-key"),
        PersistedAsyncDataMode.CapturedAtRequest
      )
    ).foreach { invalid =>
      assertFailsWith[WriterError.InvalidEffectLifecycle](Map.empty, Map.empty, List(invalid))
    }
  }

  test("JobAttempted requires a concrete owner, positive lease, and next attempt number") {
    val jobId = RefTo[TrackedJob]("job-1")
    val requested = Event.JobRequested(
      eventEnvelope("job-requested"),
      jobId,
      "ReportJob",
      Json.obj(),
      Nil,
      runAt = Instant.ofEpochMilli(100L),
      groupKey = "",
      priority = 0,
      principal = JobPrincipal.unprivilegedSystem
    )
    def attempted(
        attemptNumber: Int = 1,
        workerId: Option[String] = Some("worker-a"),
        startedAt: Instant = Instant.ofEpochMilli(100L),
        leaseUntil: Option[Instant] = Some(Instant.ofEpochMilli(200L))
    ): Event.JobAttempted =
      Event.JobAttempted(
        eventEnvelope(s"job-attempted-$attemptNumber"),
        jobId,
        attemptNumber,
        workerId,
        startedAt,
        leaseUntil
      )

    assertValidatesOk(Map.empty, Map.empty, List(requested, attempted()))
    List(
      attempted(attemptNumber = 0),
      attempted(workerId = None),
      attempted(workerId = Some("  ")),
      attempted(leaseUntil = None),
      attempted(leaseUntil = Some(Instant.ofEpochMilli(100L))),
      attempted(leaseUntil = Some(Instant.ofEpochMilli(99L))),
      attempted(attemptNumber = 2)
    ).foreach { invalid =>
      assertFailsWith[WriterError.InvalidJobAttempt](
        Map.empty,
        Map.empty,
        List(requested, invalid)
      )
    }
  }

  test("JobAttempted requires an existing non-terminal job but leaves due-time fencing to worker") {
    val jobId = RefTo[TrackedJob]("job-eligible")
    val requested = Event.JobRequested(
      eventEnvelope("job-eligible-requested"),
      jobId,
      "ReportJob",
      Json.obj(),
      Nil,
      runAt = Instant.ofEpochMilli(1000L),
      groupKey = "",
      priority = 0,
      principal = JobPrincipal.unprivilegedSystem
    )
    val first = Event.JobAttempted(
      eventEnvelope("job-eligible-attempt-1"),
      jobId,
      1,
      Some("worker-a"),
      startedAt = Instant.ofEpochMilli(100L),
      leaseUntil = Some(Instant.ofEpochMilli(200L))
    )
    val recovered = Event.JobAttempted(
      eventEnvelope("job-eligible-attempt-2"),
      jobId,
      2,
      Some("worker-b"),
      startedAt = Instant.ofEpochMilli(150L),
      leaseUntil = Some(Instant.ofEpochMilli(250L))
    )
    val succeeded = Event.JobSucceeded(
      eventEnvelope("job-eligible-succeeded"),
      jobId,
      attemptNumber = 1,
      finishedAt = Instant.ofEpochMilli(150L)
    )

    assertFailsWith[WriterError.MissingRef](Map.empty, Map.empty, List(first))
    // Structural validation deliberately does not decide whether the old lease is due. The
    // worker's compare-and-append condition owns that time-sensitive race under the writer lock.
    assertValidatesOk(Map.empty, Map.empty, List(requested, first, recovered))
    assertFailsWith[WriterError.InvalidJobAttempt](
      Map.empty,
      Map.empty,
      List(requested, first, succeeded, recovered)
    )
  }

  test("JobLeaseRenewed must exactly and monotonically extend the current open attempt") {
    val jobId = RefTo[TrackedJob]("job-renew")
    val requested = Event.JobRequested(
      eventEnvelope("job-renew-requested"),
      jobId,
      "ReportJob",
      Json.obj(),
      Nil,
      runAt = Instant.ofEpochMilli(100L),
      groupKey = "",
      priority = 0,
      principal = JobPrincipal.unprivilegedSystem
    )
    val attempted = Event.JobAttempted(
      eventEnvelope("job-renew-attempted"),
      jobId,
      attemptNumber = 1,
      workerId = Some("worker-a"),
      startedAt = Instant.ofEpochMilli(100L),
      leaseUntil = Some(Instant.ofEpochMilli(200L))
    )
    def renewal(
        attemptNumber: Int = 1,
        workerId: String = "worker-a",
        previousLeaseUntil: Long = 200L,
        renewedAt: Long = 150L,
        leaseUntil: Long = 300L
    ): Event.JobLeaseRenewed =
      Event.JobLeaseRenewed(
        eventEnvelope(s"job-renewed-$attemptNumber-$leaseUntil"),
        jobId,
        attemptNumber,
        workerId,
        Instant.ofEpochMilli(previousLeaseUntil),
        Instant.ofEpochMilli(renewedAt),
        Instant.ofEpochMilli(leaseUntil)
      )

    assertValidatesOk(Map.empty, Map.empty, List(requested, attempted, renewal()))
    assertValidatesOk(
      Map.empty,
      Map.empty,
      List(
        requested,
        attempted,
        renewal(),
        renewal(previousLeaseUntil = 300L, renewedAt = 250L, leaseUntil = 400L)
      )
    )
    assertFailsWith[WriterError.MissingRef](Map.empty, Map.empty, List(renewal()))
    List(
      renewal(attemptNumber = 0),
      renewal(attemptNumber = 2),
      renewal(workerId = ""),
      renewal(workerId = "worker-b"),
      renewal(previousLeaseUntil = 199L),
      renewal(renewedAt = 200L),
      renewal(renewedAt = 99L),
      renewal(leaseUntil = 200L),
      renewal(leaseUntil = 199L)
    ).foreach { invalid =>
      assertFailsWith[WriterError.InvalidJobLeaseRenewal](
        Map.empty,
        Map.empty,
        List(requested, attempted, invalid)
      )
    }

    val succeeded = Event.JobSucceeded(
      eventEnvelope("job-renew-succeeded"),
      jobId,
      attemptNumber = 1,
      finishedAt = Instant.ofEpochMilli(180L)
    )
    assertFailsWith[WriterError.InvalidJobLeaseRenewal](
      Map.empty,
      Map.empty,
      List(requested, attempted, succeeded, renewal())
    )
  }

  test("JobSucceeded and JobFailed must close the exact currently open attempt") {
    val jobId = RefTo[TrackedJob]("job-outcome")
    val requested = Event.JobRequested(
      eventEnvelope("job-outcome-requested"),
      jobId,
      "ReportJob",
      Json.obj(),
      Nil,
      runAt = Instant.ofEpochMilli(100L),
      groupKey = "",
      priority = 0,
      principal = JobPrincipal.unprivilegedSystem
    )
    val attempted = Event.JobAttempted(
      eventEnvelope("job-outcome-attempted"),
      jobId,
      attemptNumber = 1,
      workerId = Some("worker-a"),
      startedAt = Instant.ofEpochMilli(100L),
      leaseUntil = Some(Instant.ofEpochMilli(200L))
    )
    def succeeded(number: Int): Event.JobSucceeded =
      Event.JobSucceeded(
        eventEnvelope(s"job-succeeded-$number"),
        jobId,
        number,
        Instant.ofEpochMilli(150L)
      )
    def failed(number: Int): Event.JobFailed =
      Event.JobFailed(
        eventEnvelope(s"job-failed-$number"),
        jobId,
        number,
        "boom",
        Instant.ofEpochMilli(150L),
        None
      )

    assertValidatesOk(Map.empty, Map.empty, List(requested, attempted, succeeded(1)))
    assertValidatesOk(Map.empty, Map.empty, List(requested, attempted, failed(1)))
    List(succeeded(1), failed(1)).foreach { outcome =>
      assertFailsWith[WriterError.InvalidJobOutcome](
        Map.empty,
        Map.empty,
        List(requested, outcome)
      )
    }
    List(succeeded(2), failed(2)).foreach { outcome =>
      assertFailsWith[WriterError.InvalidJobOutcome](
        Map.empty,
        Map.empty,
        List(requested, attempted, outcome)
      )
    }
    assertFailsWith[WriterError.InvalidJobOutcome](
      Map.empty,
      Map.empty,
      List(requested, attempted, succeeded(1), failed(1))
    )
  }

  test("JobCancelled requires an existing nonterminal job") {
    val jobId = RefTo[TrackedJob]("job-cancel")
    val requested = Event.JobRequested(
      eventEnvelope("job-cancel-requested"),
      jobId,
      "ReportJob",
      Json.obj(),
      Nil,
      runAt = Instant.ofEpochMilli(100L),
      groupKey = "",
      priority = 0,
      principal = JobPrincipal.unprivilegedSystem
    )
    val attempted = Event.JobAttempted(
      eventEnvelope("job-cancel-attempted"),
      jobId,
      1,
      Some("worker-a"),
      Instant.ofEpochMilli(100L),
      Some(Instant.ofEpochMilli(200L))
    )
    val succeeded = Event.JobSucceeded(
      eventEnvelope("job-cancel-succeeded"),
      jobId,
      1,
      Instant.ofEpochMilli(150L)
    )
    val cancelled =
      Event.JobCancelled(eventEnvelope("job-cancelled"), jobId, "admin", Instant.ofEpochMilli(160L))

    assertValidatesOk(Map.empty, Map.empty, List(requested, cancelled))
    assertValidatesOk(Map.empty, Map.empty, List(requested, attempted, cancelled))
    assertFailsWith[WriterError.MissingRef](Map.empty, Map.empty, List(cancelled))
    assertFailsWith[WriterError.InvalidJobOutcome](
      Map.empty,
      Map.empty,
      List(requested, attempted, succeeded, cancelled)
    )
    assertFailsWith[WriterError.InvalidJobOutcome](
      Map.empty,
      Map.empty,
      List(
        requested,
        cancelled,
        Event.JobCancelled(
          eventEnvelope("cancel-again"),
          jobId,
          "admin",
          Instant.ofEpochMilli(170L)
        )
      )
    )
  }

  // Batch transitive validation

  test("batch-transitive: post can ref user CREATED earlier in the same batch") {
    val defs = Map(
      EntityName("user") -> EntityDef[Json](name = EntityName("user"), fields = Map.empty),
      EntityName("post") -> EntityDef[Json](
        name = EntityName("post"),
        fields = Map("author" -> FieldDef.Ref(required = true, entity = EntityName("user")))
      )
    )
    val batch: List[Event] = List(
      created("user", "u1", Map.empty),
      created("post", "p1", Map("author" -> Json.fromString("u1")))
    )
    assertValidatesOk(defs, Map.empty, batch)
  }

  test("batch-transitive: same batch reversed -> RefNotFound on the first event") {
    val defs = Map(
      EntityName("user") -> EntityDef[Json](name = EntityName("user"), fields = Map.empty),
      EntityName("post") -> EntityDef[Json](
        name = EntityName("post"),
        fields = Map("author" -> FieldDef.Ref(required = true, entity = EntityName("user")))
      )
    )
    val batch: List[Event] = List(
      created("post", "p1", Map("author" -> Json.fromString("u1"))),
      created("user", "u1", Map.empty)
    )
    val err = expectFailsWith[WriterError.RefNotFound](defs, Map.empty, batch)
    assertEquals(err.ref, "u1")
  }

  test("batch-transitive: delete-then-update fails with MissingRef") {
    val defs =
      Map(
        EntityName("e") -> EntityDef[Json](
          name = EntityName("e"),
          fields = Map("name" -> FieldDef.Str(required = false))
        )
      )
    val state: RawDb = Map(EntityName("e") -> Map(Ref("r1") -> Map.empty))
    val batch: List[Event] = List(
      deleted("e", "r1"),
      updated("e", "r1", Map("name" -> Json.fromString("late")))
    )
    assertFailsWith[WriterError.MissingRef](defs, state, batch)
  }

  // Error code verification

  test("error codes are stable SCREAMING_SNAKE identifiers") {
    val defs = Map(
      EntityName("e") -> EntityDef[Json](
        name = EntityName("e"),
        fields = Map("n" -> FieldDef.Num(required = true, kind = NumberKind.Decimal))
      )
    )
    assertFailsWithCode(
      defs,
      Map.empty,
      List(created("e", "1", Map("n" -> Json.fromString("x")))),
      "TYPE_MISMATCH"
    )
    assertFailsWithCode(
      Map.empty,
      Map.empty,
      List(created("ghost", "1", Map.empty)),
      "UNKNOWN_ENTITY"
    )
    assertFailsWithCode(
      defs,
      Map.empty,
      List(updated("e", "ghost", Map("n" -> Json.fromInt(1)))),
      "MISSING_REF"
    )
    assertFailsWithCode(
      defs,
      Map.empty,
      List(created("e", "1", Map("n" -> Json.fromInt(1), "extra" -> Json.True))),
      "UNKNOWN_FIELD"
    )
    assertFailsWithCode(
      defs,
      Map.empty,
      List(created("e", "1", Map.empty)),
      "REQUIRED_FIELD_MISSING"
    )
  }

  // Framework id protection (writer + projection)
  // Framework-managed keys (id/createdAt/updatedAt) in a payload are "tolerated but ignored":
  // the projection re-pins all three, and the writer rejects a payload id that DISAGREES with
  // the event ref (silently discarding a divergent id would hide a caller bug).

  private val ffNames = FrameworkFieldNames("id", "createdAt", "updatedAt")
  private val ffDefs: Map[EntityName, EntityDef[?]] =
    Map(
      EntityName("e") -> EntityDef[Json](
        name = EntityName("e"),
        fields = Map("name" -> FieldDef.Str(required = true)),
        frameworkFields = Some(ffNames)
      )
    )
  private val ffRow: RawDb =
    Map(
      EntityName("e") -> Map(
        Ref("r1") -> Map(
          "id" -> Json.fromString("r1"),
          "name" -> Json.fromString("original"),
          "createdAt" -> Json.fromLong(100L),
          "updatedAt" -> Json.fromLong(100L)
        )
      )
    )

  test("framework id: payload id matching the ref is tolerated on create and update") {
    assertValidatesOk(
      ffDefs,
      Map.empty,
      List(created("e", "r1", Map("id" -> Json.fromString("r1"), "name" -> Json.fromString("x"))))
    )
    assertValidatesOk(
      ffDefs,
      ffRow,
      List(updated("e", "r1", Map("id" -> Json.fromString("r1"), "name" -> Json.fromString("y"))))
    )
  }

  test("framework id: EntityCreated payload id disagreeing with ref -> FrameworkIdMismatch") {
    val err = expectFailsWith[WriterError.FrameworkIdMismatch](
      ffDefs,
      Map.empty,
      List(
        created("e", "r1", Map("id" -> Json.fromString("OTHER"), "name" -> Json.fromString("x")))
      )
    )
    assertEquals(err.code, "FRAMEWORK_ID_MISMATCH")
    assert(err.message.contains("OTHER"), err.message)
  }

  test("framework id: FieldUpdated payload id disagreeing with ref -> FrameworkIdMismatch") {
    assertFailsWith[WriterError.FrameworkIdMismatch](
      ffDefs,
      ffRow,
      List(updated("e", "r1", Map("id" -> Json.fromString("OTHER"))))
    )
    // Non-string id is also a mismatch, not a silent pass.
    assertFailsWith[WriterError.FrameworkIdMismatch](
      ffDefs,
      ffRow,
      List(updated("e", "r1", Map("id" -> Json.fromInt(42))))
    )
  }

  test("projection: FieldUpdated payload cannot overwrite framework id (pinned from ref)") {
    val ev = updated(
      "e",
      "r1",
      Map("id" -> Json.fromString("OTHER"), "name" -> Json.fromString("renamed"))
    )
    val projected = Projection.applyEvent(ffRow, ev, ffDefs)
    val instance = projected(EntityName("e"))(Ref("r1"))
    assertEquals(instance("id"), Json.fromString("r1"), "id must stay pinned to the ref")
    assertEquals(instance("name"), Json.fromString("renamed"))
    assertEquals(instance("createdAt"), Json.fromLong(100L), "createdAt must be preserved")
  }

  test("projection: EntityCreated payload cannot overwrite framework id (pinned from ref)") {
    val ev = created(
      "e",
      "r1",
      Map("id" -> Json.fromString("OTHER"), "name" -> Json.fromString("x"))
    )
    val projected = Projection.applyEvent(Map.empty, ev, ffDefs)
    val instance = projected(EntityName("e"))(Ref("r1"))
    assertEquals(instance("id"), Json.fromString("r1"), "id must stay pinned to the ref")
  }

  // System-entity guard (allowSystemEntities)
  // The default for `allowSystemEntities` is `false` — handlers go through this path and must
  // NEVER be allowed to write events on framework-owned entities (e.g. `MigrationRecord`).
  // Internal boot paths set the flag to `true` to write markers.

  private val sysDefs: Map[EntityName, EntityDef[?]] =
    Map(
      EntityName("sys") -> EntityDef[Json](
        name = EntityName("sys"),
        fields = Map("label" -> FieldDef.Str(required = true)),
        system = true
      )
    )
  private val sysRow: RawDb =
    Map(EntityName("sys") -> Map(Ref("s1") -> Map("label" -> Json.fromString("hello"))))

  test("system entity: EntityCreated rejected by default") {
    assertFailsWith[WriterError.SystemEntityNotWritable](
      sysDefs,
      Map.empty,
      List(created("sys", "s1", Map("label" -> Json.fromString("nope"))))
    )
  }

  test("public validators preserve the first failing validation stage and error") {
    val event = created("sys", "s1", Map("label" -> Json.fromInt(42)))
    val expected = WriterError.SystemEntityNotWritable(EntityName("sys"))

    assertEquals(
      Writer.validateBatchErrors(sysDefs, TypedDb.detached(sysRow), List(event)),
      Left(List(expected))
    )
    assertEquals(
      Writer.validateBatch(sysDefs, TypedDb.detached(sysRow), List(event)),
      Left(expected)
    )
  }

  test("system entity: FieldUpdated rejected by default") {
    assertFailsWith[WriterError.SystemEntityNotWritable](
      sysDefs,
      sysRow,
      List(updated("sys", "s1", Map("label" -> Json.fromString("changed"))))
    )
  }

  test("system entity: EntityDeleted rejected by default") {
    assertFailsWith[WriterError.SystemEntityNotWritable](
      sysDefs,
      sysRow,
      List(deleted("sys", "s1"))
    )
  }

  test("system entity: allowSystemEntities=true permits all three event kinds") {
    val createBatch = List(created("sys", "s2", Map("label" -> Json.fromString("ok"))))
    val updateBatch = List(updated("sys", "s1", Map("label" -> Json.fromString("ok"))))
    val deleteBatch = List(deleted("sys", "s1"))
    Writer.validateBatch(
      sysDefs,
      TypedDb.detached(Map.empty),
      createBatch,
      allowSystemEntities = true
    ) match
      case Right(()) => ()
      case Left(err) => fail(s"create should pass when allowed, got: $err")
    Writer.validateBatch(
      sysDefs,
      TypedDb.detached(sysRow),
      updateBatch,
      allowSystemEntities = true
    ) match
      case Right(()) => ()
      case Left(err) => fail(s"update should pass when allowed, got: $err")
    Writer.validateBatch(
      sysDefs,
      TypedDb.detached(sysRow),
      deleteBatch,
      allowSystemEntities = true
    ) match
      case Right(()) => ()
      case Left(err) => fail(s"delete should pass when allowed, got: $err")
  }

  test("system entity: non-system events in the same batch still pass under default flag") {
    // A batch mixing a regular entity event and a system entity event is rejected because of the
    // system one, but the regular event alone validates fine. This pins that the guard is
    // event-level, not batch-level.
    val mixedDefs = sysDefs ++ Map(
      EntityName("e") -> EntityDef[Json](
        name = EntityName("e"),
        fields = Map("name" -> FieldDef.Str(required = true))
      )
    )
    val regularOnly = List(created("e", "r1", Map("name" -> Json.fromString("hi"))))
    assertValidatesOk(mixedDefs, Map.empty, regularOnly)
    val mixed = regularOnly ++ List(created("sys", "s1", Map("label" -> Json.fromString("x"))))
    assertFailsWith[WriterError.SystemEntityNotWritable](mixedDefs, Map.empty, mixed)
  }

  // FieldSanity — the pure predicates behind the TypeMismatch messages above.
  // The writer tests can only observe "rejected"; these pin WHICH diagnosis was
  // reached, which is the part that makes the message actionable.

  test("isCalendarDate accepts a well-formed date") {
    assertEquals(FieldSanity.isCalendarDate("2026-08-10"), true)
  }

  test("isCalendarDate accepts the first and last day of a month") {
    assertEquals(FieldSanity.isCalendarDate("2026-01-01"), true)
    assertEquals(FieldSanity.isCalendarDate("2026-12-31"), true)
  }

  test("isCalendarDate rejects a shape that is not exactly YYYY-MM-DD") {
    assertEquals(FieldSanity.isCalendarDate(""), false)
    assertEquals(FieldSanity.isCalendarDate("2026-8-10"), false)
    assertEquals(FieldSanity.isCalendarDate("26-08-10"), false)
    assertEquals(FieldSanity.isCalendarDate("2026/08/10"), false)
    assertEquals(FieldSanity.isCalendarDate("2026-08-10T00:00:00Z"), false)
    assertEquals(FieldSanity.isCalendarDate(" 2026-08-10"), false)
    assertEquals(FieldSanity.isCalendarDate("2026-08-10 "), false)
  }

  test("isCalendarDate rejects an out-of-range month") {
    assertEquals(FieldSanity.isCalendarDate("2026-00-10"), false)
    assertEquals(FieldSanity.isCalendarDate("2026-13-10"), false)
  }

  test("isCalendarDate rejects a day outside the month's real length") {
    assertEquals(FieldSanity.isCalendarDate("2026-01-00"), false)
    assertEquals(FieldSanity.isCalendarDate("2026-01-32"), false)
    assertEquals(FieldSanity.isCalendarDate("2026-04-31"), false)
    assertEquals(FieldSanity.isCalendarDate("2026-04-30"), true)
  }

  test("isCalendarDate applies the full Gregorian leap rule to February 29") {
    assertEquals(FieldSanity.isCalendarDate("2024-02-29"), true, "2024 is divisible by 4")
    assertEquals(FieldSanity.isCalendarDate("2026-02-29"), false, "2026 is not a leap year")
    assertEquals(FieldSanity.isCalendarDate("1900-02-29"), false, "century, not divisible by 400")
    assertEquals(FieldSanity.isCalendarDate("2000-02-29"), true, "divisible by 400")
    assertEquals(FieldSanity.isCalendarDate("2026-02-28"), true)
  }

  test("checkDateTimeMs accepts a plain millisecond timestamp") {
    assertEquals(FieldSanity.checkDateTimeMs(1_754_784_000_000L), None)
  }

  test("checkDateTimeMs accepts both ends of the supported range") {
    assertEquals(FieldSanity.checkDateTimeMs(FieldSanity.DateTimeMinMs), None)
    assertEquals(FieldSanity.checkDateTimeMs(FieldSanity.DateTimeMaxMs), None)
  }

  test("checkDateTimeMs reports OutOfRange one millisecond past either end") {
    assertEquals(
      FieldSanity.checkDateTimeMs(FieldSanity.DateTimeMinMs - 1L),
      Some(FieldSanity.DateTimeIssue.OutOfRange)
    )
    assertEquals(
      FieldSanity.checkDateTimeMs(FieldSanity.DateTimeMaxMs + 1L),
      Some(FieldSanity.DateTimeIssue.OutOfRange)
    )
  }

  test("checkDateTimeMs reports LooksLikeSeconds for a value that decodes to the early 1970s") {
    // The actionable diagnosis: the caller multiplied by 1 instead of 1000.
    assertEquals(
      FieldSanity.checkDateTimeMs(1_754_784_000L),
      Some(FieldSanity.DateTimeIssue.LooksLikeSeconds)
    )
    assertEquals(FieldSanity.checkDateTimeMs(0L), Some(FieldSanity.DateTimeIssue.LooksLikeSeconds))
  }

  test("the seconds suspicion window ends exactly at SecondsSuspicionMaxMs") {
    assertEquals(
      FieldSanity.checkDateTimeMs(FieldSanity.SecondsSuspicionMaxMs - 1L),
      Some(FieldSanity.DateTimeIssue.LooksLikeSeconds)
    )
    assertEquals(FieldSanity.checkDateTimeMs(FieldSanity.SecondsSuspicionMaxMs), None)
  }

  test("a negative timestamp inside the range is neither out of range nor seconds-suspicious") {
    // The suspicion branch is guarded on `ms >= 0`, so a pre-1970 date stays a valid instant.
    assertEquals(FieldSanity.checkDateTimeMs(-1L), None)
    assertEquals(FieldSanity.checkDateTimeMs(-1_000_000_000L), None)
  }

  test("an out-of-range negative timestamp reports OutOfRange, never LooksLikeSeconds") {
    assertEquals(
      FieldSanity.checkDateTimeMs(Long.MinValue),
      Some(FieldSanity.DateTimeIssue.OutOfRange)
    )
  }

  test("moneyCentsInRange accepts zero and both magnitude limits") {
    assertEquals(FieldSanity.moneyCentsInRange(0L), true)
    assertEquals(FieldSanity.moneyCentsInRange(FieldSanity.MoneyMaxAbsCents), true)
    assertEquals(FieldSanity.moneyCentsInRange(-FieldSanity.MoneyMaxAbsCents), true)
  }

  test("moneyCentsInRange rejects one cent past either limit") {
    assertEquals(FieldSanity.moneyCentsInRange(FieldSanity.MoneyMaxAbsCents + 1L), false)
    assertEquals(FieldSanity.moneyCentsInRange(-FieldSanity.MoneyMaxAbsCents - 1L), false)
  }

  test("moneyCentsInRange is two-sided, so Long.MinValue cannot slip through an abs()") {
    assertEquals(FieldSanity.moneyCentsInRange(Long.MinValue), false)
    assertEquals(FieldSanity.moneyCentsInRange(Long.MaxValue), false)
  }
