package marcel.test

import java.time.Instant

import io.circe.Json
import marcel.core.*
import marcel.entity.EntitySchemaCheck
import marcel.policy.{
  CapturedField,
  EntityPolicyRegistry,
  EntityRecordPolicy,
  RecordKind,
  RecordReferenceMode,
  RecordReferencePolicy,
  TransitionFactPolicy
}
import marcel.read.*
import marcel.rules.*
import marcel.schema.*
import marcel.write.*
import munit.FunSuite

class EntityRecordPolicySpec extends FunSuite:
  private def env(id: String): EventEnvelope =
    EventEnvelope(EventId(id), Instant.ofEpochMilli(100L), TxnId("txn"), None)

  private def definition(
      name: String,
      fields: Map[String, FieldDef],
      policy: EntityRecordPolicy,
      workflow: Option[WorkflowDef] = None
  ): EntityDef[Json] =
    EntityDef[Json](EntityName(name), fields, workflow = workflow).withRecordPolicy(policy)

  test("durable immutable records reject updates and deletes"):
    val name = EntityName("receipt")
    val value = definition(
      "receipt",
      Map("total" -> FieldDef.Num(true, NumberKind.Decimal)),
      EntityRecordPolicy(name, RecordKind.ImmutableRecord)
    )
    val state = Map(name -> Map(Ref("r1") -> Map("total" -> Json.fromInt(10))))
    val update = Event.FieldUpdated(
      env("update"),
      name,
      Ref("r1"),
      Map("total" -> Json.fromInt(20)),
      Version(1)
    )
    val delete = Event.EntityDeleted(env("delete"), name, Ref("r1"), Version(1))
    assertEquals(
      Writer
        .validateBatchErrors(Map(name -> value), TypedDb.detached(state), List(update))
        .swap
        .toOption
        .get
        .head
        .code,
      "IMMUTABLE_RECORD_UPDATED"
    )
    assertEquals(
      Writer
        .validateBatchErrors(Map(name -> value), TypedDb.detached(state), List(delete))
        .swap
        .toOption
        .get
        .head
        .code,
      "DURABLE_RECORD_DELETE_FORBIDDEN"
    )

  test("lifecycle records accept only their lifecycle field"):
    val name = EntityName("booking")
    val value = definition(
      "booking",
      Map("terms" -> FieldDef.Str(true), "status" -> FieldDef.Str(true)),
      EntityRecordPolicy(
        name,
        RecordKind.LifecycleRecord,
        lifecycleField = Some("status")
      ),
      workflow = Some(
        WorkflowDef(
          "status",
          "Open",
          List(TransitionDef("close", "Open", "Closed")),
          Set("Closed"),
          deletableFrom = Some(Set("Open"))
        )
      )
    )
    val state = Map(
      name -> Map(
        Ref("b1") -> Map("terms" -> Json.fromString("fixed"), "status" -> Json.fromString("Open"))
      )
    )
    val status = Event.FieldUpdated(
      env("status"),
      name,
      Ref("b1"),
      Map("status" -> Json.fromString("Closed")),
      Version(1),
      Some("close")
    )
    val terms = Event.FieldUpdated(
      env("terms"),
      name,
      Ref("b1"),
      Map("terms" -> Json.fromString("rewritten")),
      Version(1)
    )
    val unlabeledStatus = Event.FieldUpdated(
      env("unlabeled-status"),
      name,
      Ref("b1"),
      Map("status" -> Json.fromString("Closed")),
      Version(1)
    )
    val deleteOpen = Event.EntityDeleted(env("delete-open"), name, Ref("b1"), Version(1))
    val closedState = Map(
      name -> Map(
        Ref("b1") -> Map(
          "terms" -> Json.fromString("fixed"),
          "status" -> Json.fromString("Closed")
        )
      )
    )
    assertEquals(
      Writer.validateBatchErrors(Map(name -> value), TypedDb.detached(state), List(status)),
      Right(())
    )
    assertEquals(
      Writer
        .validateBatchErrors(Map(name -> value), TypedDb.detached(state), List(unlabeledStatus))
        .swap
        .toOption
        .get
        .head
        .code,
      "INVALID_TRANSITION_LABEL"
    )
    assertEquals(
      Writer.validateBatchErrors(Map(name -> value), TypedDb.detached(state), List(deleteOpen)),
      Right(())
    )
    assertEquals(
      Writer
        .validateBatchErrors(Map(name -> value), TypedDb.detached(closedState), List(deleteOpen))
        .swap
        .toOption
        .get
        .head
        .code,
      "DURABLE_RECORD_DELETE_FORBIDDEN"
    )
    assertEquals(
      Writer
        .validateBatchErrors(Map(name -> value), TypedDb.detached(state), List(terms))
        .swap
        .toOption
        .get
        .head
        .code,
      "LIFECYCLE_TERMS_UPDATED"
    )

  test("capture enrichment canonicalizes values from the referenced row"):
    val serviceName = EntityName("service")
    val bookingName = EntityName("booking")
    val service = definition(
      "service",
      Map("name" -> FieldDef.Str(true)),
      EntityRecordPolicy.currentState(serviceName)
    )
    val booking = definition(
      "booking",
      Map(
        "serviceId" -> FieldDef.Ref(true, serviceName),
        "serviceName" -> FieldDef.Str(true)
      ),
      EntityRecordPolicy(
        bookingName,
        RecordKind.ImmutableRecord,
        references = List(
          RecordReferencePolicy(
            "serviceId",
            RecordReferenceMode.Capture,
            List(CapturedField("name", "serviceName"))
          )
        )
      )
    )
    val defs = Map(serviceName -> service, bookingName -> booking)
    val state = Map(serviceName -> Map(Ref("s1") -> Map("name" -> Json.fromString("Haircut"))))
    val create = Event.EntityCreated(
      env("create"),
      bookingName,
      Ref("b1"),
      Map(
        "serviceId" -> Json.fromString("s1"),
        "serviceName" -> Json.fromString("forged")
      ),
      Version(1)
    )
    val enriched = RecordCapture
      .enrichEvents(defs, state, List(create))
      .toOption
      .get
      .head
      .asInstanceOf[Event.EntityCreated]
    assertEquals(enriched.data("serviceName"), Json.fromString("Haircut"))

  test("capture enrichment sees a source created earlier in the same transaction"):
    val serviceName = EntityName("service")
    val bookingName = EntityName("booking")
    val service = definition(
      "service",
      Map("name" -> FieldDef.Str(true)),
      EntityRecordPolicy.currentState(serviceName)
    )
    val booking = definition(
      "booking",
      Map(
        "serviceId" -> FieldDef.Ref(true, serviceName),
        "serviceName" -> FieldDef.Str(true)
      ),
      EntityRecordPolicy(
        bookingName,
        RecordKind.ImmutableRecord,
        references = List(
          RecordReferencePolicy(
            "serviceId",
            RecordReferenceMode.Capture,
            List(CapturedField("name", "serviceName"))
          )
        )
      )
    )
    val defs = Map(serviceName -> service, bookingName -> booking)
    val createService = Event.EntityCreated(
      env("service"),
      serviceName,
      Ref("s1"),
      Map("name" -> Json.fromString("Haircut")),
      Version(1)
    )
    val createBooking = Event.EntityCreated(
      env("booking"),
      bookingName,
      Ref("b1"),
      Map(
        "serviceId" -> Json.fromString("s1"),
        "serviceName" -> Json.fromString("placeholder")
      ),
      Version(1)
    )
    val enriched = RecordCapture
      .enrichEvents(defs, Map.empty, List(createService, createBooking))
      .toOption
      .get(1)
      .asInstanceOf[Event.EntityCreated]
    assertEquals(enriched.data("serviceName"), Json.fromString("Haircut"))

  test("a declared transition fact is exactly one immutable subject fact"):
    val bookingName = EntityName("booking")
    val factName = EntityName("bookingCancellation")
    val booking = definition(
      "booking",
      Map("status" -> FieldDef.Str(true)),
      EntityRecordPolicy(
        bookingName,
        RecordKind.LifecycleRecord,
        lifecycleField = Some("status"),
        transitionFacts = List(
          TransitionFactPolicy("cancel", factName, "bookingId")
        )
      ),
      workflow = Some(
        WorkflowDef(
          "status",
          "Confirmed",
          List(TransitionDef("cancel", "Confirmed", "Cancelled")),
          Set("Cancelled")
        )
      )
    )
    val fact = definition(
      "bookingCancellation",
      Map("bookingId" -> FieldDef.Ref(true, bookingName)),
      EntityRecordPolicy(factName, RecordKind.ImmutableRecord)
    )
    val defs = Map(bookingName -> booking, factName -> fact)
    val state = Map(
      bookingName -> Map(Ref("b1") -> Map("status" -> Json.fromString("Confirmed")))
    )
    val transition = Event.FieldUpdated(
      env("transition"),
      bookingName,
      Ref("b1"),
      Map("status" -> Json.fromString("Cancelled")),
      Version(1),
      Some("cancel")
    )
    assertEquals(
      Writer
        .validateBatchErrors(defs, TypedDb.detached(state), List(transition))
        .swap
        .toOption
        .get
        .head
        .code,
      "TRANSITION_FACT_CARDINALITY"
    )
    val createdFact = Event.EntityCreated(
      env("fact"),
      factName,
      Ref("f1"),
      Map("bookingId" -> Json.fromString("b1")),
      Version(1)
    )
    assertEquals(
      Writer.validateBatchErrors(defs, TypedDb.detached(state), List(transition, createdFact)),
      Right(())
    )

  test("transition enrichment stamps the verified edge on its fact"):
    val bookingName = EntityName("booking")
    val factName = EntityName("bookingCancellation")
    val booking = definition(
      "booking",
      Map("status" -> FieldDef.Str(true)),
      EntityRecordPolicy(
        bookingName,
        RecordKind.LifecycleRecord,
        lifecycleField = Some("status"),
        transitionFacts = List(
          TransitionFactPolicy(
            "cancel",
            factName,
            "bookingId",
            Some("fromStatus"),
            Some("toStatus")
          )
        )
      )
    )
    val fact = definition(
      "bookingCancellation",
      Map(
        "bookingId" -> FieldDef.Ref(true, bookingName),
        "fromStatus" -> FieldDef.Str(true),
        "toStatus" -> FieldDef.Str(true)
      ),
      EntityRecordPolicy(factName, RecordKind.ImmutableRecord)
    )
    val defs = Map(bookingName -> booking, factName -> fact)
    val state = Map(
      bookingName -> Map(Ref("b1") -> Map("status" -> Json.fromString("Confirmed")))
    )
    val transition = Event.FieldUpdated(
      env("transition"),
      bookingName,
      Ref("b1"),
      Map("status" -> Json.fromString("Cancelled")),
      Version(1),
      Some("cancel")
    )
    val createdFact = Event.EntityCreated(
      env("fact"),
      factName,
      Ref("f1"),
      Map(
        "bookingId" -> Json.fromString("b1"),
        "fromStatus" -> Json.fromString("forged"),
        "toStatus" -> Json.fromString("forged")
      ),
      Version(1)
    )
    val enriched = RecordCapture
      .enrichEvents(defs, state, List(transition, createdFact))
      .toOption
      .get(1)
      .asInstanceOf[Event.EntityCreated]
    assertEquals(enriched.data("fromStatus"), Json.fromString("Confirmed"))
    assertEquals(enriched.data("toStatus"), Json.fromString("Cancelled"))

  test("a complete policy registry rejects schema drift"):
    val firstName = EntityName("first")
    val secondName = EntityName("second")
    val first = definition(
      "first",
      Map.empty,
      EntityRecordPolicy.currentState(firstName)
    )
    val second = definition(
      "second",
      Map.empty,
      EntityRecordPolicy.currentState(secondName)
    )
    val error = intercept[IllegalArgumentException] {
      EntityPolicyRegistry
        .of(EntityRecordPolicy.currentState(firstName))
        .applyTo(List(first, second))
    }
    assert(error.getMessage.contains("missing record policies: second"))

  private object PendingParticipant:
    val bookingName = EntityName("booking")
    val serviceName = EntityName("service")
    val participantName = EntityName("participant")
    val cancellationName = EntityName("bookingCancellation")
    val bookingPolicy = EntityRecordPolicy(
      bookingName,
      RecordKind.LifecycleRecord,
      lifecycleField = Some("status"),
      references = List(
        RecordReferencePolicy(
          "serviceId",
          RecordReferenceMode.Capture,
          capturedFields = List(CapturedField("name", "serviceName"))
        ),
        RecordReferencePolicy(
          "hostId",
          RecordReferenceMode.Capture,
          capturedFields = List(CapturedField("name", "hostName"))
        )
      ),
      transitionFacts = List(TransitionFactPolicy("cancel", cancellationName, "bookingId"))
    )
    val otherPolicies = List(
      EntityRecordPolicy.currentState(serviceName),
      EntityRecordPolicy.currentState(participantName),
      EntityRecordPolicy(cancellationName, RecordKind.ImmutableRecord)
    )
    val registry = EntityPolicyRegistry
      .of(bookingPolicy :: otherPolicies*)
      .withPending(Set(participantName, cancellationName))
    val booking = EntityDef[Json](
      bookingName,
      Map(
        "status" -> FieldDef.Str(true),
        "serviceId" -> FieldDef.Ref(true, serviceName),
        "serviceName" -> FieldDef.Str(true),
        "hostId" -> FieldDef.Ref(true, participantName),
        "hostName" -> FieldDef.Str(true)
      ),
      workflow = Some(
        WorkflowDef(
          "status",
          "Confirmed",
          List(TransitionDef("cancel", "Confirmed", "Cancelled")),
          Set("Cancelled")
        )
      )
    )
    val service = EntityDef[Json](serviceName, Map("name" -> FieldDef.Str(true)))
    val participant = EntityDef[Json](participantName, Map("name" -> FieldDef.Str(true)))
    val cancellation =
      EntityDef[Json](cancellationName, Map("bookingId" -> FieldDef.Ref(true, bookingName)))

  test("a pending entity outside Schema sets aside only the references and facts naming it"):
    import PendingParticipant.*
    val applied = registry.applyTo(List(booking, service))
    assertEquals(applied.map(_.name), List(bookingName, serviceName))
    assertEquals(applied.head.recordPolicy.references.map(_.field), List("serviceId"))
    assertEquals(applied.head.recordPolicy.transitionFacts, Nil)
    assertEquals(EntitySchemaCheck.check(applied), Nil)

  test("a pending entity registered in Schema gets its policy and the references naming it"):
    import PendingParticipant.*
    val applied = registry.applyTo(List(booking, service, participant, cancellation))
    val appliedBooking = applied.find(_.name == bookingName).get
    assertEquals(
      appliedBooking.recordPolicy.references.map(_.field),
      List("serviceId", "hostId")
    )
    assertEquals(appliedBooking.recordPolicy.transitionFacts.map(_.entity), List(cancellationName))
    assertEquals(
      applied.find(_.name == cancellationName).get.recordPolicy.kind,
      RecordKind.ImmutableRecord
    )
    assertEquals(EntitySchemaCheck.check(applied), Nil)

  test("a complete registry rejects a policy for an entity outside Schema that is not pending"):
    import PendingParticipant.*
    val error = intercept[IllegalArgumentException] {
      EntityPolicyRegistry
        .of(bookingPolicy :: otherPolicies*)
        .withPending(Set(cancellationName))
        .applyTo(List(booking, service))
    }
    assert(
      error.getMessage.contains("record policies for unknown entities: participant"),
      error.getMessage
    )

  test("a transition fact naming an entity outside the contract still fails the self-check"):
    import PendingParticipant.*
    val ghostFactPolicy = bookingPolicy.copy(
      transitionFacts = List(TransitionFactPolicy("cancel", EntityName("ghost"), "bookingId"))
    )
    val applied = EntityPolicyRegistry
      .of(ghostFactPolicy :: otherPolicies*)
      .withPending(Set(participantName, cancellationName))
      .applyTo(List(booking, service))
    val errors = EntitySchemaCheck.check(applied)
    assert(errors.contains("entity 'booking': transition fact 'ghost' is not declared"), errors)

  test("a pending entity must have a policy"):
    import PendingParticipant.*
    val error = intercept[IllegalArgumentException] {
      EntityPolicyRegistry.of(otherPolicies*).withPending(Set(bookingName))
    }
    assert(
      error.getMessage.contains("pending entities without a policy: booking"),
      error.getMessage
    )

  test("boot self-check rejects ambiguous capture ownership"):
    val serviceName = EntityName("service")
    val bookingName = EntityName("booking")
    val service = definition(
      "service",
      Map("name" -> FieldDef.Str(true)),
      EntityRecordPolicy.currentState(serviceName)
    )
    val booking = definition(
      "booking",
      Map(
        "serviceId" -> FieldDef.Ref(true, serviceName),
        "alternateServiceId" -> FieldDef.Ref(true, serviceName),
        "serviceName" -> FieldDef.Str(true)
      ),
      EntityRecordPolicy(
        bookingName,
        RecordKind.ImmutableRecord,
        references = List(
          RecordReferencePolicy(
            "serviceId",
            RecordReferenceMode.Capture,
            List(CapturedField("name", "serviceName"))
          ),
          RecordReferencePolicy(
            "alternateServiceId",
            RecordReferenceMode.Capture,
            List(CapturedField("name", "serviceName"))
          )
        )
      )
    )
    assert(
      EntitySchemaCheck
        .check(List(service, booking))
        .exists(_.contains("capture target 'serviceName' has more than one owner"))
    )

  test("schema hash canonicalizes record policy collection order"):
    val target = EntityName("target")
    val name = EntityName("receipt")
    val fields = Map(
      "firstId" -> FieldDef.Ref(true, target),
      "secondId" -> FieldDef.Ref(true, target)
    )
    val firstPolicy = EntityRecordPolicy(
      name,
      RecordKind.ImmutableRecord,
      deletableFrom = Set("draft", "new"),
      references = List(
        RecordReferencePolicy("firstId", RecordReferenceMode.Identity),
        RecordReferencePolicy("secondId", RecordReferenceMode.Identity)
      )
    )
    val secondPolicy = firstPolicy.copy(
      deletableFrom = Set("new", "draft"),
      references = firstPolicy.references.reverse
    )
    val first = definition("receipt", fields, firstPolicy)
    val second = definition("receipt", fields, secondPolicy)
    assertEquals(SchemaHash.of(List(first)), SchemaHash.of(List(second)))

  // The optimistic path must never invent a partial row: where `enrichEvents` returns Left, the
  // client-side enrichment silently drops the event and waits for the authoritative patch.

  private val captureServiceName = EntityName("service")
  private val captureBookingName = EntityName("booking")

  private val captureServiceDef = definition(
    "service",
    Map("name" -> FieldDef.Str(true)),
    EntityRecordPolicy.currentState(captureServiceName)
  )

  private def bookingDefWith(mode: RecordReferenceMode) = definition(
    "booking",
    Map(
      "serviceId" -> FieldDef.Ref(true, captureServiceName),
      "serviceName" -> FieldDef.Str(true)
    ),
    EntityRecordPolicy(
      captureBookingName,
      RecordKind.ImmutableRecord,
      references = List(
        RecordReferencePolicy("serviceId", mode, List(CapturedField("name", "serviceName")))
      )
    )
  )

  private val captureDefs: Map[EntityName, EntityDef[?]] = Map(
    captureServiceName -> captureServiceDef,
    captureBookingName -> bookingDefWith(RecordReferenceMode.Capture)
  )

  private def createService(ref: String, fields: (String, Json)*): Event =
    Event.EntityCreated(
      env(s"service-$ref"),
      captureServiceName,
      Ref(ref),
      fields.toMap,
      Version(1)
    )

  private def createBooking(ref: String, serviceRef: String, claimedName: String): Event =
    Event.EntityCreated(
      env(s"booking-$ref"),
      captureBookingName,
      Ref(ref),
      Map(
        "serviceId" -> Json.fromString(serviceRef),
        "serviceName" -> Json.fromString(claimedName)
      ),
      Version(1)
    )

  private def capturedNameOf(event: Event): Json = event match
    case created: Event.EntityCreated => created.data("serviceName")
    case other => fail(s"expected an EntityCreated, got: $other")

  test("enrichOptimistic overwrites a forged captured value with the referenced row's own"):
    val state =
      Map(captureServiceName -> Map(Ref("s1") -> Map("name" -> Json.fromString("Haircut"))))
    val enriched = RecordCapture.enrichOptimistic(
      captureDefs,
      state,
      List(createBooking("b1", "s1", "forged"))
    )
    assertEquals(enriched.map(capturedNameOf), List(Json.fromString("Haircut")))

  test("enrichOptimistic drops a create whose capture source is not hydrated"):
    assertEquals(
      RecordCapture.enrichOptimistic(captureDefs, Map.empty, List(createBooking("b1", "s1", "x"))),
      Nil
    )

  test("enrichEvents reports the same missing source as an error instead of dropping it"):
    RecordCapture.enrichEvents(captureDefs, Map.empty, List(createBooking("b1", "s1", "x"))) match
      case Left(errors) =>
        assertEquals(errors.map(OperationError.code), List("CAPTURE_SOURCE_MISSING"))
      case Right(events) => fail(s"a missing capture source must not enrich: $events")

  private class OptionalCaptureFixture(goalField: FieldDef):
    val planName = EntityName("studyPlan")
    val sessionName = EntityName("studySession")
    val plan = definition(
      "studyPlan",
      Map("goal" -> goalField),
      EntityRecordPolicy.currentState(planName)
    )
    val session = definition(
      "studySession",
      Map(
        "planId" -> FieldDef.Ref(true, planName),
        "planGoal" -> goalField
      ),
      EntityRecordPolicy(
        sessionName,
        RecordKind.ImmutableRecord,
        references = List(
          RecordReferencePolicy(
            "planId",
            RecordReferenceMode.Capture,
            List(CapturedField("goal", "planGoal"))
          )
        )
      )
    )
    val defs: Map[EntityName, EntityDef[?]] = Map(planName -> plan, sessionName -> session)

    def stateWithPlan(fields: (String, Json)*): RawDb =
      Map(planName -> Map(Ref("p1") -> fields.toMap))

    def createSession(fields: (String, Json)*): Event =
      Event.EntityCreated(
        env("session"),
        sessionName,
        Ref("s1"),
        Map("planId" -> Json.fromString("p1")) ++ fields,
        Version(1)
      )

    def createdData(state: RawDb, create: Event): Map[String, Json] =
      val enriched = RecordCapture.enrichEvents(defs, state, List(create)) match
        case Right(events) => events
        case Left(errors) => fail(s"capture enrichment failed: $errors")
      assertEquals(Writer.validateBatchErrors(defs, TypedDb.detached(state), enriched), Right(()))
      enriched match
        case List(created: Event.EntityCreated) => created.data
        case other => fail(s"expected one EntityCreated, got: $other")

    def projectedSession(state: RawDb, create: Event): Map[String, Json] =
      RecordCapture
        .enrichOptimistic(defs, state, List(create))
        .foldLeft(state)((projected, event) => Projection.applyEvent(projected, event, defs))
        .get(sessionName)
        .flatMap(_.get(Ref("s1")))
        .getOrElse(fail("the optimistic batch dropped the session create"))

  private object OptionalCapture extends OptionalCaptureFixture(FieldDef.Str(false))

  private object DefaultedCapture
      extends OptionalCaptureFixture(FieldDef.Str(false, Some("fallback")))

  test("capturing an absent optional source field creates the record without the target"):
    import OptionalCapture.*
    assertEquals(
      createdData(stateWithPlan(), createSession("planGoal" -> Json.fromString("forged"))),
      Map("planId" -> Json.fromString("p1"))
    )

  test("capturing a null optional source field copies the null"):
    import OptionalCapture.*
    assertEquals(
      createdData(stateWithPlan("goal" -> Json.Null), createSession()),
      Map("planId" -> Json.fromString("p1"), "planGoal" -> Json.Null)
    )

  test("a null source field with a default does not project the default into the record"):
    import DefaultedCapture.*
    assertEquals(
      projectedSession(stateWithPlan("goal" -> Json.Null), createSession())
        .filter((field, _) => field == "planId" || field == "planGoal"),
      Map("planId" -> Json.fromString("p1"), "planGoal" -> Json.Null)
    )

  test("enrichOptimistic keeps an optional capture whose source has no value"):
    import OptionalCapture.*
    assertEquals(
      projectedSession(stateWithPlan(), createSession("planGoal" -> Json.fromString("forged")))
        .filter((field, _) => field == "planId" || field == "planGoal"),
      Map("planId" -> Json.fromString("p1"))
    )

  test("the writer rejects a target value when the optional source holds null"):
    import OptionalCapture.*
    val errors = Writer.validateBatchErrors(
      defs,
      TypedDb.detached(stateWithPlan("goal" -> Json.Null)),
      List(createSession("planGoal" -> Json.fromString("forged")))
    )
    assertEquals(errors.left.map(_.map(_.code)), Left(List("CAPTURED_FIELD_MISMATCH")))

  test("capturing a present optional source field copies its value"):
    import OptionalCapture.*
    assertEquals(
      createdData(stateWithPlan("goal" -> Json.fromString("Pass calculus")), createSession()),
      Map("planId" -> Json.fromString("p1"), "planGoal" -> Json.fromString("Pass calculus"))
    )

  test("the writer rejects a captured value the absent optional source does not carry"):
    import OptionalCapture.*
    val errors = Writer.validateBatchErrors(
      defs,
      TypedDb.detached(stateWithPlan()),
      List(createSession("planGoal" -> Json.fromString("forged")))
    )
    assertEquals(errors.left.map(_.map(_.code)), Left(List("CAPTURED_FIELD_MISMATCH")))

  test("enrichEvents rejects a required capture whose source row lacks the field"):
    val state =
      Map(captureServiceName -> Map(Ref("s1") -> Map("label" -> Json.fromString("Haircut"))))
    RecordCapture.enrichEvents(captureDefs, state, List(createBooking("b1", "s1", "x"))) match
      case Left(errors) =>
        assertEquals(errors.map(OperationError.code), List("CAPTURE_SOURCE_FIELD_MISSING"))
      case Right(events) => fail(s"a required capture without a source value enriched: $events")

  test("the writer rejects a required capture whose source row lacks the field"):
    val state =
      Map(captureServiceName -> Map(Ref("s1") -> Map("label" -> Json.fromString("Haircut"))))
    val errors = Writer.validateBatchErrors(
      captureDefs,
      TypedDb.detached(state),
      List(createBooking("b1", "s1", "Haircut"))
    )
    assertEquals(errors.left.map(_.map(_.code)), Left(List("CAPTURED_FIELD_MISMATCH")))

  test("enrichOptimistic drops a create whose source row lacks the captured field"):
    val state =
      Map(captureServiceName -> Map(Ref("s1") -> Map("label" -> Json.fromString("Haircut"))))
    assertEquals(
      RecordCapture.enrichOptimistic(captureDefs, state, List(createBooking("b1", "s1", "x"))),
      Nil
    )

  test("enrichOptimistic keeps the events that follow a dropped one"):
    val service = createService("s1", "name" -> Json.fromString("Haircut"))
    val enriched = RecordCapture.enrichOptimistic(
      captureDefs,
      Map.empty,
      List(createBooking("b1", "missing", "x"), service)
    )
    assertEquals(enriched, List(service))

  test("enrichOptimistic sees a source created earlier in the same batch"):
    val enriched = RecordCapture.enrichOptimistic(
      captureDefs,
      Map.empty,
      List(
        createService("s1", "name" -> Json.fromString("Haircut")),
        createBooking("b1", "s1", "x")
      )
    )
    assertEquals(enriched.size, 2)
    assertEquals(capturedNameOf(enriched(1)), Json.fromString("Haircut"))

  test("enrichOptimistic leaves an Identity reference untouched, missing target included"):
    val identityDefs: Map[EntityName, EntityDef[?]] = Map(
      captureServiceName -> captureServiceDef,
      captureBookingName -> bookingDefWith(RecordReferenceMode.Identity)
    )
    val booking = createBooking("b1", "s1", "client-supplied")
    assertEquals(
      RecordCapture.enrichOptimistic(identityDefs, Map.empty, List(booking)),
      List(booking)
    )

  test("enrichOptimistic passes non-create events through unchanged"):
    val update = Event.FieldUpdated(
      env("update"),
      captureBookingName,
      Ref("b1"),
      Map("serviceName" -> Json.fromString("renamed")),
      Version(1)
    )
    assertEquals(RecordCapture.enrichOptimistic(captureDefs, Map.empty, List(update)), List(update))

  test("enrichOptimistic passes through a create for an entity outside the known defs"):
    val stranger = Event.EntityCreated(
      env("stranger"),
      EntityName("stranger"),
      Ref("x1"),
      Map("value" -> Json.fromString("v")),
      Version(1)
    )
    assertEquals(
      RecordCapture.enrichOptimistic(captureDefs, Map.empty, List(stranger)),
      List(stranger)
    )

  test("enrichOptimistic on an empty batch returns an empty batch"):
    assertEquals(RecordCapture.enrichOptimistic(captureDefs, Map.empty, Nil), Nil)

  test("enrichOptimistic stamps the verified transition edge on its fact"):
    val bookingName = EntityName("booking")
    val factName = EntityName("bookingCancellation")
    val booking = definition(
      "booking",
      Map("status" -> FieldDef.Str(true)),
      EntityRecordPolicy(
        bookingName,
        RecordKind.LifecycleRecord,
        lifecycleField = Some("status"),
        transitionFacts = List(
          TransitionFactPolicy(
            "cancel",
            factName,
            "bookingId",
            Some("fromStatus"),
            Some("toStatus")
          )
        )
      )
    )
    val fact = definition(
      "bookingCancellation",
      Map(
        "bookingId" -> FieldDef.Ref(true, bookingName),
        "fromStatus" -> FieldDef.Str(true),
        "toStatus" -> FieldDef.Str(true)
      ),
      EntityRecordPolicy(factName, RecordKind.ImmutableRecord)
    )
    val defs: Map[EntityName, EntityDef[?]] = Map(bookingName -> booking, factName -> fact)
    val state = Map(bookingName -> Map(Ref("b1") -> Map("status" -> Json.fromString("Confirmed"))))
    val transition = Event.FieldUpdated(
      env("transition"),
      bookingName,
      Ref("b1"),
      Map("status" -> Json.fromString("Cancelled")),
      Version(1),
      Some("cancel")
    )
    val createdFact = Event.EntityCreated(
      env("fact"),
      factName,
      Ref("f1"),
      Map(
        "bookingId" -> Json.fromString("b1"),
        "fromStatus" -> Json.fromString("forged"),
        "toStatus" -> Json.fromString("forged")
      ),
      Version(1)
    )
    RecordCapture.enrichOptimistic(defs, state, List(transition, createdFact))(1) match
      case created: Event.EntityCreated =>
        assertEquals(created.data("fromStatus"), Json.fromString("Confirmed"))
        assertEquals(created.data("toStatus"), Json.fromString("Cancelled"))
      case other => fail(s"expected the stamped fact, got: $other")

  test("contract durability must match the compiled entity annotation"):
    val name = EntityName("presence")
    val compiled = EntityDef[Json](name, Map.empty, ephemeral = true)
    val error = intercept[IllegalArgumentException] {
      compiled.withRecordPolicy(EntityRecordPolicy.currentState(name, durable = true))
    }
    assert(error.getMessage.contains("does not match compiled entity"))
