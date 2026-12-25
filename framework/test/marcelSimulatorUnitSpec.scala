package marcel.simulator

import marcel.server.AppPublicUrl

import cats.data.NonEmptyList
import io.circe.Json
import marcel.effects.{
  Clock,
  CommandPortRegistry,
  EmailSender,
  FakeEmailSender,
  FakeLedger,
  FakePager,
  IdempotentWriteEffect,
  ReadEffect,
  Ledger,
  LivePager,
  MovableClock,
  Pager,
  PortFakes,
  PortSubstitution,
  SampleRegistry,
  SystemClock,
  PortFailure
}
import marcel.i18n.TestMessages
import marcel.boot.RuntimeOptions
import marcel.core.{
  CommandName,
  EntityName,
  Event,
  EventEnvelope,
  EventId,
  OperationError,
  QueryName,
  Ref,
  RefTo,
  TxnId,
  Version
}
import marcel.entity.{MarcelEntity, User}
import marcel.jobs.TrackedJob
import marcel.policy.ReadPolicy
import marcel.values.DomainPrimitiveFailure

import java.time.Instant
import java.time.temporal.ChronoUnit
import scala.concurrent.duration.{Duration, DurationInt}

/** Unit tests for the simulator's pure parts; nothing here boots an app. */

object SimulatorUnitFixtures:
  val anaRef: Ref = Ref("0198a0a0-0000-7000-8000-000000000001")
  val biaRef: Ref = Ref("0198a0a0-0000-7000-8000-000000000002")
  val corteRef: Ref = Ref("0198a0a0-0000-7000-8000-000000000003")
  val userRef: Ref = Ref("0198a0a0-0000-7000-8000-0000000000ff")
  val reminderRef: Ref = Ref("0198a0a0-0000-7000-8000-00000000000f")

  val professional: EntityName = EntityName("professional")
  val service: EntityName = EntityName("service")
  val reminder: EntityName = EntityName("reminder")

  private def envelope(id: String): EventEnvelope =
    EventEnvelope(EventId(id), Instant.EPOCH, TxnId("txn-1"))

  def created(entityTypeName: EntityName, ref: Ref): Event =
    Event.EntityCreated(
      envelope(s"ev-${ref.value}-${entityTypeName.value}"),
      entityTypeName,
      ref,
      Map("id" -> Json.fromString(ref.value)),
      Version(1)
    )

  def effectRequested(effectType: String, recipient: String): Event =
    Event.EffectRequested(
      envelope(s"ev-effect-$effectType-$recipient"),
      RefTo[marcel.effects.TrackedEffect](s"te-$recipient"),
      effectType,
      marcel.effects.EffectDeliveryMode.AtMostOnce,
      None,
      Json.obj("contactEmail" -> Json.fromString(recipient)),
      Nil,
      marcel.async.JobPrincipal.unprivilegedSystem
    )

  def rows(entityTypeName: EntityName, byRef: (Ref, Json)*): marcel.core.RawDb =
    Map(
      entityTypeName -> byRef.map { (ref, json) =>
        ref -> json.asObject.map(_.toMap).getOrElse(Map.empty[String, Json])
      }.toMap
    )

class ScenarioRefSpec extends munit.FunSuite:

  test("a sentinel string is replaced by the bound ref"):
    val payload = Json.obj("professionalId" -> Json.fromString(ScenarioRef.sentinel("ana")))
    assertEquals(
      ScenarioRef.substitute(payload, Map("ana" -> SimulatorUnitFixtures.anaRef)),
      Right(Json.obj("professionalId" -> Json.fromString(SimulatorUnitFixtures.anaRef.value)))
    )

  test("sentinels are replaced inside nested objects and arrays"):
    val payload = Json.obj(
      "wrapper" -> Json.obj("serviceId" -> Json.fromString(ScenarioRef.sentinel("corte"))),
      "professionalIds" -> Json.arr(Json.fromString(ScenarioRef.sentinel("ana")))
    )
    val substituted = ScenarioRef.substitute(
      payload,
      Map(
        "ana" -> SimulatorUnitFixtures.anaRef,
        "corte" -> SimulatorUnitFixtures.corteRef
      )
    )
    assertEquals(
      substituted,
      Right(
        Json.obj(
          "wrapper" -> Json.obj(
            "serviceId" -> Json.fromString(SimulatorUnitFixtures.corteRef.value)
          ),
          "professionalIds" -> Json.arr(Json.fromString(SimulatorUnitFixtures.anaRef.value))
        )
      )
    )

  test("a string that merely contains the prefix is left alone"):
    val payload =
      Json.obj("note" -> Json.fromString(s"see ${ScenarioRef.prefix}ana for details"))
    assertEquals(ScenarioRef.substitute(payload, Map.empty), Right(payload))

  test("a string that is exactly the bare prefix is reported as an unresolved empty name"):
    // Never a legitimate payload value: the prefix is reserved, so failing loudly beats guessing.
    val payload = Json.obj("note" -> Json.fromString(ScenarioRef.prefix))
    assertEquals(
      ScenarioRef.substitute(
        payload,
        Map("ana" -> SimulatorUnitFixtures.anaRef)
      ),
      Left(NonEmptyList.of(""))
    )

  test("a sentinel continuing into prose is reported whole, never half-substituted"):
    // "ana" IS bound; the remainder "ana for details" is not — the whole remainder is the name.
    val payload =
      Json.obj("note" -> Json.fromString(s"${ScenarioRef.prefix}ana for details"))
    assertEquals(
      ScenarioRef.substitute(
        payload,
        Map("ana" -> SimulatorUnitFixtures.anaRef)
      ),
      Left(NonEmptyList.of("ana for details"))
    )

  test("a payload with no sentinel is returned unchanged"):
    val payload = Json.obj("name" -> Json.fromString("Ana"), "minutes" -> Json.fromInt(30))
    assertEquals(ScenarioRef.substitute(payload, Map.empty), Right(payload))

  test("every unresolvable name is reported at once, without repeats"):
    val payload = Json.obj(
      "first" -> Json.fromString(ScenarioRef.sentinel("prof")),
      "second" -> Json.fromString(ScenarioRef.sentinel("svc")),
      "third" -> Json.fromString(ScenarioRef.sentinel("prof"))
    )
    assertEquals(
      ScenarioRef.substitute(payload, Map.empty),
      Left(NonEmptyList.of("prof", "svc"))
    )

  test("a partially resolvable payload still fails, naming only what is missing"):
    val payload = Json.obj(
      "known" -> Json.fromString(ScenarioRef.sentinel("ana")),
      "unknown" -> Json.fromString(ScenarioRef.sentinel("prof"))
    )
    assertEquals(
      ScenarioRef.substitute(payload, Map("ana" -> SimulatorUnitFixtures.anaRef)),
      Left(NonEmptyList.of("prof"))
    )

class ScenarioBindingsSpec extends munit.FunSuite:
  import SimulatorUnitFixtures.{anaRef, biaRef, corteRef, created, professional, service, userRef}

  test("createdRefsByEntityName groups creation events by entity, in creation order"):
    val events = List(
      created(professional, anaRef),
      created(service, corteRef),
      created(professional, biaRef)
    )
    assertEquals(
      ScenarioBindings.createdRefsByEntityName(events),
      Map(professional -> List(anaRef, biaRef), service -> List(corteRef))
    )

  test("createdRefsByEntityName ignores events that are not creations"):
    assertEquals(
      ScenarioBindings.createdRefsByEntityName(Nil),
      Map.empty[EntityName, List[Ref]]
    )

  test("`.as` resolves when the step created exactly one entity of that type"):
    val creates =
      List(CreatedBinding("ana", professional, BindingCardinality.ExactlyOne))
    assertEquals(
      ScenarioBindings.resolve(creates, Map(professional -> List(anaRef))),
      Right(List("ana" -> ScenarioValue.CreatedRef(anaRef)))
    )

  test("`.as` of a marcel.entity.User binds an actor, not a plain created ref"):
    val creates = List(
      CreatedBinding("bob", ScenarioBindings.userEntityName, BindingCardinality.ExactlyOne)
    )
    assertEquals(
      ScenarioBindings.resolve(creates, Map(ScenarioBindings.userEntityName -> List(userRef))),
      Right(List("bob" -> ScenarioValue.RegisteredUser(userRef)))
    )

  test(
    "`.asAllOf` of a marcel.entity.User stays a collective binding, which no actor position accepts"
  ):
    val creates = List(
      CreatedBinding("todos", ScenarioBindings.userEntityName, BindingCardinality.AllCreated)
    )
    assertEquals(
      ScenarioBindings.resolve(creates, Map(ScenarioBindings.userEntityName -> List(userRef))),
      Right(List("todos" -> ScenarioValue.CreatedRefs(List(userRef))))
    )

  test("`.as` fails when the step created none of that type"):
    val binding = CreatedBinding("ana", professional, BindingCardinality.ExactlyOne)
    assertEquals(
      ScenarioBindings.resolve(List(binding), Map.empty),
      Left(UnsatisfiedCreation(binding, Nil))
    )

  test("`.as` fails when the step created two of that type"):
    val binding = CreatedBinding("ana", professional, BindingCardinality.ExactlyOne)
    assertEquals(
      ScenarioBindings.resolve(List(binding), Map(professional -> List(anaRef, biaRef))),
      Left(UnsatisfiedCreation(binding, List(anaRef, biaRef)))
    )

  test("`.asAllOf` collects every created entity of that type, in creation order"):
    val creates = List(CreatedBinding("everyone", professional, BindingCardinality.AllCreated))
    assertEquals(
      ScenarioBindings.resolve(creates, Map(professional -> List(anaRef, biaRef))),
      Right(List("everyone" -> ScenarioValue.CreatedRefs(List(anaRef, biaRef))))
    )

  test("`.asAllOf` accepts a step that created none — an empty collective binding is legal"):
    val creates = List(CreatedBinding("everyone", professional, BindingCardinality.AllCreated))
    assertEquals(
      ScenarioBindings.resolve(creates, Map.empty),
      Right(List("everyone" -> ScenarioValue.CreatedRefs(Nil)))
    )

  test("two bindings on one step both resolve, keeping their declared order"):
    val creates = List(
      CreatedBinding("ana", professional, BindingCardinality.ExactlyOne),
      CreatedBinding("corte", service, BindingCardinality.ExactlyOne)
    )
    val resolved = ScenarioBindings.resolve(
      creates,
      Map(professional -> List(anaRef), service -> List(corteRef))
    )
    assertEquals(resolved.map(_.map(_._1)), Right(List("ana", "corte")))

  test("the first unsatisfied binding is the one reported"):
    val first = CreatedBinding("ana", professional, BindingCardinality.ExactlyOne)
    val second = CreatedBinding("corte", service, BindingCardinality.ExactlyOne)
    assertEquals(
      ScenarioBindings.resolve(List(first, second), Map.empty),
      Left(UnsatisfiedCreation(first, Nil))
    )

  test("a single binding offers its ref for substitution; every other kind offers none"):
    assertEquals(ScenarioValue.CreatedRef(anaRef).substitutableRef, Some(anaRef))
    assertEquals(ScenarioValue.RegisteredUser(userRef).substitutableRef, Some(userRef))
    assertEquals(
      ScenarioValue.CreatedRefs(List(anaRef, biaRef)).substitutableRef,
      None
    )
    assertEquals(
      ScenarioValue.Answered(QueryName("OpenSlotsQuery"), List(1)).substitutableRef,
      None
    )
    assertEquals(ScenarioValue.Captured(7).substitutableRef, None)

  test("only a registered user acts; a created row of any entity does not"):
    assertEquals(
      ScenarioValue.RegisteredUser(userRef).actingUser,
      Some(RefTo[User](userRef.value))
    )
    assertEquals(ScenarioValue.CreatedRef(anaRef).actingUser, None)
    assertEquals(ScenarioValue.CreatedRefs(List(anaRef)).actingUser, None)
    assertEquals(ScenarioValue.Answered(QueryName("OpenSlotsQuery"), List(1)).actingUser, None)
    assertEquals(ScenarioValue.Captured(7).actingUser, None)

  test("resolvableRefs exposes single bindings and hides collective ones"):
    val bindings = Map(
      "ana" -> ScenarioValue.CreatedRef(anaRef),
      "everyone" -> ScenarioValue.CreatedRefs(List(anaRef, biaRef))
    )
    assertEquals(ScenarioBindings.resolvableRefs(bindings), Map("ana" -> anaRef))

  test("read hands back the value each origin bound, at the shape a reader expects"):
    assertEquals(
      ScenarioValue.CreatedRef(anaRef).read,
      RefTo[Professional](anaRef.value)
    )
    assertEquals(
      ScenarioValue.CreatedRefs(List(anaRef, biaRef)).read,
      List(RefTo[Professional](anaRef.value), RefTo[Professional](biaRef.value))
    )
    assertEquals(ScenarioValue.RegisteredUser(userRef).read, RefTo[User](userRef.value))
    assertEquals(ScenarioValue.Answered(QueryName("OpenSlotsQuery"), List(1)).read, List(1))
    assertEquals(ScenarioValue.Captured(7).read, 7)

  test("valueOf answers the bound value, and refuses a name nothing bound"):
    val world = WorldView(Map("ana" -> ScenarioValue.CreatedRef(anaRef)))
    assertEquals(world.valueOf("ana"), RefTo[Professional](anaRef.value))
    interceptMessage[ScenarioObservationFailure]("scenario name 'bia' was never bound"):
      val _ = world.valueOf("bia")

class SimulatorTraceSpec extends munit.FunSuite:
  import SimulatorUnitFixtures.{
    anaRef,
    biaRef,
    created,
    effectRequested,
    professional,
    reminder,
    reminderRef
  }

  private val emptyWorld = WorldView(Map.empty)

  private val trace = Trace(
    steps = List(
      StepRecord.Registered(0, "dono@x.com", "owner", RefTo[User]("user-1")),
      StepRecord.CommandRan(
        1,
        CommandName("CreateProfessionalCommand"),
        ActingAs("owner"),
        CommandOutcomeRecord.Accepted(
          Map(professional -> List(anaRef)),
          List(created(professional, anaRef))
        )
      ),
      StepRecord.CommandRan(
        2,
        CommandName("BookSlotCommand"),
        Anonymous,
        CommandOutcomeRecord.Rejected(
          List(OperationError.Form("MIN_TIME_BEFORE", TestMessages.text("Too late.")))
        )
      ),
      StepRecord.Observed(3, "the salon is set up", emptyWorld),
      StepRecord.ClockAdvanced(4, 2.hours, Instant.parse("2026-01-01T11:00:00Z")),
      StepRecord.JobsFired(
        5,
        Instant.parse("2026-01-01T11:00:00Z"),
        List(
          FiredJob(
            RefTo[TrackedJob]("job-1"),
            "__marcel.TemporalRuleExecution",
            FiredJobOutcome.Succeeded,
            List(created(reminder, reminderRef), effectRequested("SlotReminder", "job@x.com"))
          )
        )
      ),
      StepRecord.CommandRan(
        6,
        CommandName("OpenWeekCommand"),
        ActingAs("owner"),
        CommandOutcomeRecord.Accepted(
          Map(professional -> List(biaRef)),
          List(effectRequested("SlotReminder", "command@x.com"))
        )
      ),
      StepRecord.EffectsDrained(
        7,
        Instant.parse("2026-01-01T11:00:00Z"),
        List(
          FiredJob(
            RefTo[TrackedJob]("job-2"),
            "__marcel.EffectExecution",
            FiredJobOutcome.Succeeded,
            Nil
          )
        )
      )
    )
  )

  test("`at` finds the world an expect step observed"):
    assertEquals(trace.at("the salon is set up"), Some(emptyWorld))

  test("`at` is empty for a label no step carried"):
    assertEquals(trace.at("nope"), None)

  test("rejections carry the step, the command and the runtime's own errors, whole"):
    assertEquals(
      trace.rejections,
      List(
        RecordedRejection(
          2,
          CommandName("BookSlotCommand"),
          List(OperationError.Form("MIN_TIME_BEFORE", TestMessages.text("Too late.")))
        )
      )
    )
    assertEquals(trace.rejections.flatMap(_.errors.map(_.code)), List("MIN_TIME_BEFORE"))

  test("firedJobs collects fireDue and drainEffects steps in order"):
    assertEquals(
      trace.firedJobs.map(_.jobId),
      List(RefTo[TrackedJob]("job-1"), RefTo[TrackedJob]("job-2"))
    )

  test("createdRefs collects every entity of a type across steps, in step order"):
    assertEquals(trace.createdRefs(professional), List(anaRef, biaRef))

  test("the typed createdRefs overload derives the schema name from the entity's own derivation"):
    assertEquals(trace.createdRefs[Professional].map(_.toRef), List(anaRef, biaRef))
    assertEquals(trace.createdRefs[Reminder].map(_.toRef), List(reminderRef))
    assertEquals(trace.createdRefs[Voucher], Nil)

  test("createdRefs counts what jobs and effects created, not only commands"):
    assertEquals(trace.createdRefs(reminder), List(reminderRef))

  test("createdRefs is empty for an entity no step created"):
    assertEquals(trace.createdRefs(EntityName("invoice")), Nil)

  test("producedEvents concatenates accepted commands and fired jobs, in step order"):
    assertEquals(
      trace.producedEvents,
      List(
        created(professional, anaRef),
        created(reminder, reminderRef),
        effectRequested("SlotReminder", "job@x.com"),
        effectRequested("SlotReminder", "command@x.com")
      )
    )

  test("producedEvents carries nothing from a rejected command: a refusal persisted nothing"):
    val rejectedOnly = Trace(
      trace.steps.filter {
        case StepRecord.CommandRan(_, _, _, _: CommandOutcomeRecord.Rejected) => true
        case _ => false
      }
    )
    assert(rejectedOnly.steps.nonEmpty, "the fixture lost its rejected step")
    assertEquals(rejectedOnly.producedEvents, Nil)

  test("requestedEffects keeps the intents a command and a job each asked for"):
    assertEquals(
      trace.requestedEffects.map(requested =>
        requested.payload.hcursor.get[String]("contactEmail").toOption
      ),
      List(Some("job@x.com"), Some("command@x.com"))
    )
    assertEquals(trace.requestedEffects.map(_.effectType).distinct, List("SlotReminder"))

  test("requestedEffects is empty for a run that asked for nothing"):
    assertEquals(Trace(Nil).requestedEffects, Nil)
    assertEquals(Trace(Nil).producedEvents, Nil)

  test("createdRefs counts the users `.register` steps minted"):
    assertEquals(trace.createdRefs[User].map(_.value), List("user-1"))
    assertEquals(trace.createdRefs(MarcelEntity.of[User].name), List(Ref("user-1")))

class FiredJobOutcomeSpec extends munit.FunSuite:
  import SimulatorUnitFixtures.{created, reminder, reminderRef}

  private val jobId = RefTo[TrackedJob]("job-1")
  private val otherJobId = RefTo[TrackedJob]("job-2")

  private def envelope(id: String): EventEnvelope =
    EventEnvelope(EventId(id), Instant.EPOCH, TxnId("txn-1"))

  private def succeeded(job: RefTo[TrackedJob]): Event =
    Event.JobSucceeded(envelope(s"ev-ok-${job.value}"), job, 1, Instant.ofEpochMilli(10L))

  private def failed(job: RefTo[TrackedJob], retryAt: Option[Instant]): Event =
    Event.JobFailed(
      envelope(s"ev-fail-${job.value}"),
      job,
      1,
      "boom",
      Instant.ofEpochMilli(10L),
      retryAt
    )

  private def cancelled(job: RefTo[TrackedJob]): Event =
    Event.JobCancelled(
      envelope(s"ev-cancel-${job.value}"),
      job,
      "temporal-reconcile",
      Instant.ofEpochMilli(10L)
    )

  test("a job that succeeded reads as Succeeded"):
    assertEquals(
      FiredJob.outcomeOf(jobId, List(created(reminder, reminderRef), succeeded(jobId))),
      Some(FiredJobOutcome.Succeeded)
    )

  test("a failed job carries the handler's error and the scheduled retry"):
    assertEquals(
      FiredJob.outcomeOf(jobId, List(failed(jobId, Some(Instant.ofEpochMilli(1234L))))),
      Some(FiredJobOutcome.Failed("boom", Some(Instant.ofEpochMilli(1234L))))
    )

  test("a failure with no retry left is still a failure"):
    assertEquals(
      FiredJob.outcomeOf(jobId, List(failed(jobId, None))),
      Some(FiredJobOutcome.Failed("boom", None))
    )

  test("a cancelled job reads as Cancelled, not as a failure"):
    assertEquals(
      FiredJob.outcomeOf(jobId, List(cancelled(jobId))),
      Some(FiredJobOutcome.Cancelled("temporal-reconcile"))
    )

  test("another job's lifecycle events never answer for this one"):
    assertEquals(
      FiredJob.outcomeOf(jobId, List(succeeded(otherJobId), failed(otherJobId, None))),
      None
    )

  test("a dispatch that appended no lifecycle event has no outcome"):
    assertEquals(FiredJob.outcomeOf(jobId, List(created(reminder, reminderRef))), None)

  test("the last lifecycle event wins when an attempt both failed and was re-settled"):
    assertEquals(
      FiredJob
        .outcomeOf(jobId, List(failed(jobId, Some(Instant.ofEpochMilli(5L))), succeeded(jobId))),
      Some(FiredJobOutcome.Succeeded)
    )

class StepDescriptionSpec extends munit.FunSuite:

  test("a command step is described by its wire name"):
    assertEquals(
      StepDescription.of(
        ScenarioStep.Command(
          Anonymous,
          CommandName("BookSlotCommand"),
          Json.obj(),
          ExpectedOutcome.Succeeds,
          Nil
        )
      ),
      ".command BookSlotCommand"
    )

  test("a register step is described by email and binding name"):
    assertEquals(
      StepDescription.of(ScenarioStep.Register("dono@x.com", "owner")),
      """.register("dono@x.com", as = "owner")"""
    )

  test("an expect step is described by its label"):
    assertEquals(
      StepDescription.of(ScenarioStep.Expect("all set", _ => ())),
      """.expect("all set")"""
    )

  test("advance, fireDue and drainEffects describe themselves"):
    assertEquals(StepDescription.of(ScenarioStep.Advance(2.hours)), ".advance(2 hours)")
    assertEquals(StepDescription.of(ScenarioStep.FireDue(Nil)), ".fireDue")
    assertEquals(StepDescription.of(ScenarioStep.DrainEffects(Nil)), ".drainEffects")

class SimulatorErrorMessageSpec extends munit.FunSuite:

  test("a duplicate binding names both the name and why `pipe` hid it"):
    val message = SimulatorError.DuplicateBindingNames(NonEmptyList.of("ana")).message
    assert(message.contains("binds ana more than once"), message)
    assert(message.contains("`.pipe(...)`"), message)

  test("an unresolved sentinel names the step, the name, and what was bound"):
    val message = SimulatorError
      .UnresolvedScenarioRef(
        4,
        ".command AssignServiceCommand",
        NonEmptyList.of("prof"),
        List("ana", "corte", "owner"),
        Nil
      )
      .message
    assert(
      message.startsWith("step 4 (.command AssignServiceCommand): 'prof' was referenced"),
      message
    )
    assert(message.contains("bound at this point: ana, corte, owner"), message)
    assert(message.contains("\"$scenario-ref:prof\""), message)
    assert(!message.contains("bound collectively"), message)

  test("an unresolved sentinel with nothing bound says so instead of printing an empty list"):
    val message =
      SimulatorError
        .UnresolvedScenarioRef(0, ".command X", NonEmptyList.of("ana"), Nil, Nil)
        .message
    assert(message.contains("bound at this point: nothing"), message)

  test("an unresolved name that IS bound — collectively — is explained, not called unbound-only"):
    val message = SimulatorError
      .UnresolvedScenarioRef(
        2,
        ".command AssignServiceCommand",
        NonEmptyList.of("slots"),
        List("owner"),
        List("slots")
      )
      .message
    assert(message.contains("bound at this point: owner"), message)
    assert(
      message.contains(
        "bound collectively with `asAllOf` (a single `ref(...)` cannot point into a list): slots"
      ),
      message
    )

  test("a creates claim with nothing created says none, and where to look"):
    val message = SimulatorError
      .SingleCreationUnsatisfied(2, ".command CreateServiceCommand", "corte", "service", Nil)
      .message
    assert(message.contains("""`creates = "corte".as[...]`"""), message)
    assert(message.contains("exactly one 'service' entity, but it created none"), message)
    assert(message.contains("does not create a service"), message)

  test("a creates claim with two created lists the refs and points at asAllOf"):
    val message = SimulatorError
      .SingleCreationUnsatisfied(
        2,
        ".command OpenWeekCommand",
        "slot",
        "slot",
        List("ref-a", "ref-b")
      )
      .message
    assert(message.contains("but it created 2 (ref-a, ref-b)"), message)
    assert(message.contains(""""slot".asAllOf[...]"""), message)

  test("an unexpected rejection shows both the code and the expecting call that would accept it"):
    val message = SimulatorError
      .UnexpectedRejection(
        6,
        ".command BookSlotCommand",
        "BookSlotCommand",
        List(
          OperationError
            .Form("MIN_TIME_BEFORE", TestMessages.text("Book at least 2 hours ahead."))
        )
      )
      .message
    assert(message.contains("expected 'BookSlotCommand' to succeed"), message)
    assert(message.contains("MIN_TIME_BEFORE: Book at least 2 hours ahead."), message)
    assert(message.contains("""expecting = RejectedWith("MIN_TIME_BEFORE")"""), message)

  test("a rejection carrying no recorded errors renders 'no error code', not an empty list"):
    val message = SimulatorError
      .UnexpectedRejection(3, ".command X", "X", Nil)
      .message
    assert(message.contains("rejected with no error code"), message)

  test("a refusal with no reason says so, and names it a framework failure not a decision"):
    val message = SimulatorError.RefusalWithoutReason(3, ".command X", "X").message
    assert(message.contains("carried no error code at all"), message)
    assert(message.contains("framework-level failure"), message)

  test("an absent expected rejection names the code that never came"):
    val message = SimulatorError
      .ExpectedRejectionMissing(6, ".command BookSlotCommand", "BookSlotCommand", "MIN_TIME_BEFORE")
      .message
    assert(message.contains("to be rejected with MIN_TIME_BEFORE, but it succeeded"), message)

  test("a rejection under the wrong code shows expected and actual"):
    val message = SimulatorError
      .RejectionCodeMismatch(
        6,
        ".command BookSlotCommand",
        "BookSlotCommand",
        "MIN_TIME_BEFORE",
        List(OperationError.Form("SLOT_TAKEN", TestMessages.text("Already booked.")))
      )
      .message
    assert(
      message.contains("rejected with MIN_TIME_BEFORE, but it was rejected with SLOT_TAKEN"),
      message
    )
    assert(message.contains("SLOT_TAKEN: Already booked."), message)

  test("an assertion failure is reported against its label"):
    val message = SimulatorError.ExpectationFailed(7, "the salon is set up", "ana is Ana").message
    assert(
      message.contains("""step 7 (.expect("the salon is set up")): the assertion failed"""),
      message
    )
    assert(message.contains("ana is Ana"), message)

  test("an unknown actor names both steps that can make a name act"):
    val message = SimulatorError.UnknownActor(3, ".command X", "cliente").message
    assert(message.contains("acts as 'cliente'"), message)
    assert(message.contains("`.register(..., as = \"...\")`"), message)
    assert(message.contains("""creates = "...".as[User]"""), message)

  test("an unknown command explains where the name came from"):
    val message = SimulatorError.UnknownCommand(3, ".command Nope", "Nope").message
    assert(message.contains("declares no command named 'Nope'"), message)

  test("an invalid registration email names the address and the reason"):
    val message =
      SimulatorError
        .InvalidEmail(0, """.register("nope")""", "nope", DomainPrimitiveFailure.InvalidEmail)
        .message
    assert(message.contains("'nope' is not a valid email address (INVALID_EMAIL)"), message)

  test("a rejected registration shows the code"):
    val message = SimulatorError
      .RegistrationRejected(
        1,
        """.register("dono@x.com", as = "owner")""",
        "dono@x.com",
        List(
          OperationError
            .Form("UNIQUENESS_VIOLATION", TestMessages.text("That email is taken."))
        )
      )
      .message
    assert(
      message.contains("registering 'dono@x.com' was rejected with UNIQUENESS_VIOLATION"),
      message
    )

  test("an undecodable query result names the step, the query and why the codec refused"):
    val message = SimulatorError
      .QueryResultUndecodable(
        4,
        """.query("owner", OpenSlotsQuery(...), as = "grid")""",
        "OpenSlotsQuery",
        "the result 'OpenSlotsQuery' answered, bound to 'grid', did not decode: Int"
      )
      .message
    assert(message.contains("step 4"), message)
    assert(message.contains("""OpenSlotsQuery(...), as = "grid""""), message)
    assert(message.contains("'OpenSlotsQuery' answered, but the result"), message)
    assert(message.contains("bound to 'grid', did not decode: Int"), message)

  test("a negative advance names each offending step, its duration, and the way out"):
    val message = SimulatorError
      .AdvanceIntoPast(
        NonEmptyList.of(
          BackwardsClockStep.ByDuration(2, (-2).hours),
          BackwardsClockStep.ByDuration(5, (-30).minutes)
        )
      )
      .message
    assert(message.contains("moves the clock backwards"), message)
    assert(message.contains("step 2 moves the clock by -2 hours"), message)
    assert(message.contains("step 5 moves the clock by -30 minutes"), message)
    assert(message.contains("Reorder the steps"), message)

  test("an advanceTo into the past names the instant it asked for and where the clock stands"):
    val message = SimulatorError
      .AdvanceIntoPast(
        NonEmptyList.of(
          BackwardsClockStep.ToInstant(
            3,
            Instant.parse("2025-12-31T09:00:00Z"),
            Instant.parse("2026-01-01T09:00:00Z")
          )
        )
      )
      .message
    assert(
      message.contains(
        "step 3 moves the clock to 2025-12-31T09:00:00Z, which it already passed at " +
          "2026-01-01T09:00:00Z"
      ),
      message
    )

  test("a same-step type conflict names the step, the type, and points at asAllOf"):
    val message = SimulatorError
      .SameStepBindingTypeConflict(NonEmptyList.of(BindingTypeConflict(3, "slot")))
      .message
    assert(message.contains("claims the same entity type more than once"), message)
    assert(message.contains("step 3 binds 'slot' twice"), message)
    assert(message.contains(""".asAllOf[...]"""), message)

  test("a never-quiescing worker names the budget and the instant"):
    val message =
      SimulatorError.JobsNeverQuiesced(8, ".fireDue", 1000, "2026-01-01T11:00:00Z").message
    assert(message.contains("after running 1000 jobs at 2026-01-01T11:00:00Z"), message)

  test("duplicate expect labels explain why one world per label matters"):
    val message = SimulatorError.DuplicateExpectLabels(NonEmptyList.of("all set")).message
    assert(message.contains("labels more than one `.expect` step 'all set'"), message)
    assert(message.contains("`trace.at(label)` reads one world per label"), message)

  test("a refused effect completion names the attempt, the reason, and the usual cause"):
    val message = SimulatorError
      .EffectCompletionRejected(
        5,
        ".fireDue",
        NonEmptyList.of(
          RejectedEffectCompletion("te-1", 1, "entity 'reminder' outside the write scope")
        )
      )
      .message
    assert(message.contains("an effect delivered, but the events its handler"), message)
    assert(
      message.contains("effect te-1 attempt 1: entity 'reminder' outside the write scope"),
      message
    )
    assert(message.contains("`AsyncWriteScope` upstream"), message)

  test("an unexpected throwable is reported with its class and message"):
    val message =
      SimulatorError.StepRaised(2, ".command X", "IllegalStateException", "boom").message
    assert(message.contains("raised IllegalStateException: boom"), message)

  test("SimulatorFailure carries the rendered message and the error itself"):
    val error = SimulatorError.DuplicateBindingNames(NonEmptyList.of("ana"))
    val failure = new SimulatorFailure(error)
    assertEquals(failure.getMessage, error.message)
    assertEquals(failure.error, error)

class MovableClockSpec extends munit.FunSuite:

  private val start = Instant.parse("2026-01-01T09:00:00Z")

  test("a fresh clock reads the instant it started at"):
    assertEquals(new MovableClock(start).currentInstant, start)

  test("advanceBy moves the clock forward and returns where it landed"):
    val clock = new MovableClock(start)
    assertEquals(clock.advanceBy(2.hours), Instant.parse("2026-01-01T11:00:00Z"))
    assertEquals(clock.currentInstant, Instant.parse("2026-01-01T11:00:00Z"))

  test("advanceBy accumulates across calls"):
    val clock = new MovableClock(start)
    val _ = clock.advanceBy(90.minutes)
    assertEquals(clock.advanceBy(30.minutes), Instant.parse("2026-01-01T11:00:00Z"))

  test("advanceBy of zero is a no-op that lands exactly where the clock stands"):
    val clock = new MovableClock(start)
    assertEquals(clock.advanceBy(Duration.Zero), start)
    assertEquals(clock.currentInstant, start)

  test("advanceBy refuses a negative duration loudly, and the clock does not move"):
    val clock = new MovableClock(start)
    val refusal = intercept[IllegalArgumentException](clock.advanceBy((-1).hour))
    assert(refusal.getMessage.contains("cannot move backwards"), refusal.getMessage)
    assertEquals(clock.currentInstant, start)

  test("advanceBy keeps a sub-millisecond duration instead of truncating it away"):
    val clock = new MovableClock(start)
    assertEquals(clock.advanceBy(500.microseconds), start.plusNanos(500000L))
    assertEquals(clock.advanceBy(1.nanosecond), start.plusNanos(500001L))

  test("fractional advances accumulate into whole millis across calls"):
    val clock = new MovableClock(start)
    val _ = clock.advanceBy(500.microseconds)
    assertEquals(clock.advanceBy(500.microseconds), start.plusNanos(1000000L))
    assertEquals(clock.currentInstant, start.plusMillis(1L))

  test("advanceBy keeps the sub-second remainder of a mixed duration"):
    val clock = new MovableClock(start)
    assertEquals(clock.advanceBy(1500.milliseconds), start.plusNanos(1500000000L))

  test("advanceBy survives a jump of centuries without truncation"):
    val clock = new MovableClock(start)
    val century = 36500L * 24L * 3600L
    assertEquals(clock.advanceBy(36500.days), start.plusSeconds(century))
    assertEquals(clock.advanceBy(36500.days), start.plusSeconds(2 * century))

  test("moveTo jumps forward to an absolute instant"):
    val clock = new MovableClock(start)
    assertEquals(
      clock.moveTo(Instant.parse("2026-01-02T09:00:00Z")),
      Instant.parse("2026-01-02T09:00:00Z")
    )
    assertEquals(clock.currentInstant, Instant.parse("2026-01-02T09:00:00Z"))

  test("moveTo jumps forward four centuries, further than a FiniteDuration of nanos holds"):
    val clock = new MovableClock(start)
    val fourCenturiesOut = start.plus(400L * 365L, ChronoUnit.DAYS)
    assertEquals(clock.moveTo(fourCenturiesOut), fourCenturiesOut)

  test("moveTo to the instant the clock already stands at is a legal no-op"):
    val clock = new MovableClock(start)
    assertEquals(clock.moveTo(start), start)
    assertEquals(clock.currentInstant, start)

  test("MovableClock.after moves an instant by whole seconds plus the sub-second nanos"):
    assertEquals(MovableClock.after(start, 90.minutes), start.plusSeconds(5400L))
    assertEquals(MovableClock.after(start, 1500.nanos), start.plusNanos(1500L))
    assertEquals(MovableClock.after(start, Duration.Zero), start)

  test("MovableClock.after carries the longest FiniteDuration there is without truncating"):
    val longestPossible = 106751.days
    assertEquals(MovableClock.after(start, longestPossible), start.plusSeconds(106751L * 86400L))

  test("moveTo into the past is refused loudly, and the clock does not move"):
    val clock = new MovableClock(start)
    val refusal = intercept[IllegalArgumentException]:
      val _ = clock.moveTo(Instant.parse("2025-12-31T09:00:00Z"))
    assert(refusal.getMessage.contains("would move the clock backwards"), refusal.getMessage)
    assert(refusal.getMessage.contains("2025-12-31T09:00:00Z"), refusal.getMessage)
    assertEquals(clock.currentInstant, start)

  test("now_! answers the same instant as currentInstant"):
    given marcel.effects.ReadEffect = marcel.effects.ReadEffect.grant
    val clock = new MovableClock(start)
    val _ = clock.advanceBy(1.hour)
    assertEquals(clock.now_!(), clock.currentInstant)

/** The per-run isolation contract's other half: a run not only gets a FRESH directory for the
  * runtime's whole storage footprint — the SQLite log with its WAL/SHM companions AND the
  * `effect-traces.jsonl`/`snapshot.json` sidecars `Runtime.create` opens next to `dbPath` — it also
  * removes all of it when the run ends, so a suite of hundreds of scenarios neither fills the temp
  * directory nor interleaves two runs' traces in one shared file.
  */
class ThrowawayRuntimeDirectorySpec extends munit.CatsEffectSuite:
  import cats.effect.IO
  import java.nio.file.{Files, Path}

  test("the run directory and every runtime artifact inside it are deleted when the run ends"):
    MarcelSimulator.throwawayRuntimeDirectory
      .use { runDirectory =>
        IO.blocking {
          val artifacts = List(
            "scenario.db",
            "scenario.db-wal",
            "scenario.db-shm",
            "effect-traces.jsonl",
            "snapshot.json"
          ).map(runDirectory.resolve)
          artifacts.foreach(artifact =>
            val _ = Files.write(artifact, Array[Byte](1))
          )
          assert(Files.isDirectory(runDirectory), "the run should see its own directory")
          runDirectory :: artifacts
        }
      }
      .flatMap { (allPaths: List[Path]) =>
        IO.blocking(
          allPaths.foreach(path => assert(!Files.exists(path), s"left behind after the run: $path"))
        )
      }

  test("two runs never share a directory, so sidecar files cannot interleave"):
    MarcelSimulator.throwawayRuntimeDirectory.use { firstDirectory =>
      MarcelSimulator.throwawayRuntimeDirectory.use { secondDirectory =>
        IO(assertNotEquals(firstDirectory, secondDirectory))
      }
    }

/** The process-wide gate serializes runs, but a queued run must still answer cancellation and
  * `timeout` while another run holds it.
  */
class ProcessGlobalConfigScopeSpec extends munit.CatsEffectSuite:
  import cats.effect.{Deferred, IO}

  test("a queued run cancels promptly instead of waiting for the holder to release"):
    for
      holderHasGate <- Deferred[IO, Unit]
      releaseHolder <- Deferred[IO, Unit]
      holder <- MarcelSimulator.processGlobalConfigScope
        .use(_ => holderHasGate.complete(()) *> releaseHolder.get)
        .start
      _ <- holderHasGate.get
      queuedReachedGate <- Deferred[IO, Unit]
      queued <- (queuedReachedGate.complete(()) *>
        MarcelSimulator.processGlobalConfigScope.use(_ => IO.never)).start
      _ <- queuedReachedGate.get
      _ <- IO.sleep(100.milliseconds)
      _ <- queued.cancel.timeout(5.seconds)
      cancelled <- queued.join
      _ <- IO(assert(cancelled.isCanceled, s"the queued run should be cancelled, was $cancelled"))
      _ <- releaseHolder.complete(())
      _ <- holder.join
      // The permit the cancelled run never took is still there for the next run.
      _ <- MarcelSimulator.processGlobalConfigScope.use_.timeout(5.seconds)
    yield ()

  test("a run queued behind a holder proceeds once the holder releases the gate"):
    for
      holderHasGate <- Deferred[IO, Unit]
      releaseHolder <- Deferred[IO, Unit]
      holder <- MarcelSimulator.processGlobalConfigScope
        .use(_ => holderHasGate.complete(()) *> releaseHolder.get)
        .start
      _ <- holderHasGate.get
      queuedHasGate <- Deferred[IO, Unit]
      queued <- MarcelSimulator.processGlobalConfigScope
        .use(_ => queuedHasGate.complete(()).void)
        .start
      stillWaiting <- queuedHasGate.tryGet
      _ <- IO(assertEquals(stillWaiting, None, "the gate should hold the second run back"))
      _ <- releaseHolder.complete(())
      _ <- holder.join
      _ <- queued.join.timeout(5.seconds)
      _ <- queuedHasGate.get.timeout(5.seconds)
    yield ()

// --- MarcelSimulator.substituted --------------------------------------------

/** A port that exists only on the WORKER side, so the refusal-union tests can prove misses from the
  * second registry are reported alongside the first's.
  */
trait ArchiveBox:
  def archive_!(document: String)(using IdempotentWriteEffect): Either[PortFailure[Nothing], Unit]

final class InertArchiveBox extends ArchiveBox:
  def archive_!(document: String)(using IdempotentWriteEffect): Either[PortFailure[Nothing], Unit] =
    Right(())

/** Worker registry sharing `Pager` with [[SampleRegistry]] — the overlap `distinctBy` collapses. */
final case class WorkerRegistry(
    clock: Clock = SystemClock,
    pager: Pager = new LivePager,
    archiveBox: ArchiveBox = new InertArchiveBox
)

/** [[MarcelSimulator.substituted]] directly: the union of both registries' misses and the
  * `distinctBy` dedup its docstring promises, plus the both-registries rebuild on success.
  */
class SubstitutedSpec extends munit.FunSuite:

  private val optionsWithPorts: RuntimeOptions[Unit, SampleRegistry, WorkerRegistry] =
    RuntimeOptions(
      appPublicUrl = AppPublicUrl.forScenarios,
      dbPath = java.nio.file.Paths.get("substituted-spec-unused.db"),
      entities = Nil,
      commandPorts = CommandPortRegistry(SampleRegistry()),
      ports = WorkerRegistry(),
      readPolicy = ReadPolicy.denyAll,
      authContextEncoder = io.circe.Encoder.encodeUnit
    )

  private def substitutedWith(
      fakes: PortFakes[?]
  ): Either[SimulatorError, RuntimeOptions[Unit, SampleRegistry, WorkerRegistry]] =
    MarcelSimulator.substituted(
      optionsWithPorts,
      PortSubstitution.derived,
      fakes.materialize + (classOf[EmailSender].getName -> new FakeEmailSender)
    )

  test("misses from BOTH registries land in one refusal, and a shared port is listed once"):
    substitutedWith(PortFakes.forApp(WorkerRegistry()).withPort[Clock](SystemClock)) match
      case Left(SimulatorError.PortsWithoutFakes(ports)) =>
        // Command-side misses first (pager, ledger), then the worker side's own (archiveBox);
        // `pager` — missing on both sides — appears exactly once.
        assertEquals(ports.toList.map(_.fieldName), List("pager", "ledger", "archiveBox"))
      case other => fail(s"expected a missing-fake refusal, got $other")

  test("with every port faked, BOTH registries are rebuilt — a shared port as ONE instance"):
    val pager = new FakePager
    val ledger = new FakeLedger
    val archiveBox = new InertArchiveBox
    substitutedWith(
      PortFakes
        .forApp(WorkerRegistry())
        .withPort[Clock](SystemClock)
        .withPort[Pager](pager)
        .withPort[Ledger](ledger)
        .withPort[ArchiveBox](archiveBox)
    ) match
      case Right(substituted) =>
        assert(substituted.commandPorts.ports.pager eq pager)
        assert(substituted.ports.pager eq pager, "the shared port must be one instance")
        assert(substituted.commandPorts.ports.ledger eq ledger)
        assert(substituted.ports.archiveBox eq archiveBox)
      case Left(error) => fail(s"unexpected refusal: ${error.message}")
