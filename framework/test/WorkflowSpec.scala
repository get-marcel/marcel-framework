package marcel.test

import java.time.Instant

import io.circe.Json
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.forms.*
import marcel.policy.*
import marcel.read.*
import marcel.rules.*
import marcel.values.*
import marcel.write.*
import marcel.codec.Codecs.given
import marcel.effects.SystemClock
import marcel.i18n.{FrameworkCopy, Message}
import munit.FunSuite
import marcel.i18n.TestMessages

/** Pure unit tests for workflow (lifecycle state machine) enforcement in the writer, the
  * `Transitions` DSL construction checks, the `derives MarcelEntity` companion pickup, and the
  * `Workflow.validateState` boot backstop. Runtime integration (generic update command rejected by
  * the writer) lives in `WorkflowRuntimeSpec`.
  */
class WorkflowSpec extends FunSuite:

  // Writer enforcement — hand-built EntityDef[Json] + WorkflowDef

  private val statusValues = List("Draft", "Submitted", "Approved", "Rejected")

  private val wf = WorkflowDef(
    field = "status",
    initial = "Draft",
    transitions = List(
      TransitionDef("submit", "Draft", "Submitted"),
      TransitionDef("approve", "Submitted", "Approved"),
      TransitionDef("reject", "Submitted", "Rejected")
    ),
    terminal = Set("Approved", "Rejected"),
    deletableFrom = Some(Set("Draft", "Rejected"))
  )

  private val ticketDef = EntityDef[Json](
    name = EntityName("ticket"),
    fields = Map(
      "title" -> FieldDef.Str(required = true),
      "status" -> FieldDef.Enum(
        required = true,
        enumName = EnumName("DocStatus"),
        values = statusValues,
        default = Some("Draft")
      )
    ),
    workflow = Some(wf)
  )

  private val defs: Map[EntityName, EntityDef[?]] = Map(ticketDef.name -> ticketDef)

  private def env(id: String): EventEnvelope =
    EventEnvelope(EventId(id), Instant.EPOCH, TxnId("txn"), None)

  private def created(ref: String, data: Map[String, Json]): Event =
    Event.EntityCreated(env("c-" + ref), EntityName("ticket"), Ref(ref), data, Version(1))

  private def updated(ref: String, data: Map[String, Json]): Event =
    Event.FieldUpdated(env("u-" + ref), EntityName("ticket"), Ref(ref), data, Version(1))

  private def deleted(ref: String): Event =
    Event.EntityDeleted(env("d-" + ref), EntityName("ticket"), Ref(ref), Version(1))

  private def ticketState(status: String): RawDb =
    Map(
      EntityName("ticket") -> Map(
        Ref("t1") -> Map("title" -> Json.fromString("x"), "status" -> Json.fromString(status))
      )
    )

  private def codesOf(result: Either[List[WriterError], Unit]): List[String] =
    result.swap.toOption.toList.flatten.map(_.code)

  test("legal edge passes"):
    val r = Writer.validateBatchErrors(
      defs,
      TypedDb.detached(ticketState("Draft")),
      List(updated("t1", Map("status" -> Json.fromString("Submitted"))))
    )
    assertEquals(r, Right(()))

  test("illegal edge is rejected with ILLEGAL_TRANSITION"):
    val r = Writer.validateBatchErrors(
      defs,
      TypedDb.detached(ticketState("Draft")),
      List(updated("t1", Map("status" -> Json.fromString("Approved"))))
    )
    assertEquals(codesOf(r), List("ILLEGAL_TRANSITION"))

  test("same-value update on the workflow field passes (no self-edge needed)"):
    val r = Writer.validateBatchErrors(
      defs,
      TypedDb.detached(ticketState("Draft")),
      List(updated("t1", Map("status" -> Json.fromString("Draft"))))
    )
    assertEquals(r, Right(()))

  test("terminal rows freeze: any FieldUpdated is rejected, workflow field or not"):
    val viaStatus = Writer.validateBatchErrors(
      defs,
      TypedDb.detached(ticketState("Approved")),
      List(updated("t1", Map("status" -> Json.fromString("Draft"))))
    )
    assertEquals(codesOf(viaStatus), List("TERMINAL_STATE"))

    val viaTitle = Writer.validateBatchErrors(
      defs,
      TypedDb.detached(ticketState("Approved")),
      List(updated("t1", Map("title" -> Json.fromString("renamed"))))
    )
    assertEquals(codesOf(viaTitle), List("TERMINAL_STATE"))

  test("create must carry the initial state (or omit the field)"):
    val wrong = Writer.validateBatchErrors(
      defs,
      TypedDb.detached(Map.empty),
      List(
        created(
          "t1",
          Map("title" -> Json.fromString("x"), "status" -> Json.fromString("Submitted"))
        )
      )
    )
    assertEquals(codesOf(wrong), List("INVALID_INITIAL_STATE"))

    val explicit = Writer.validateBatchErrors(
      defs,
      TypedDb.detached(Map.empty),
      List(
        created("t1", Map("title" -> Json.fromString("x"), "status" -> Json.fromString("Draft")))
      )
    )
    assertEquals(explicit, Right(()))

    val omitted = Writer.validateBatchErrors(
      defs,
      TypedDb.detached(Map.empty),
      List(created("t1", Map("title" -> Json.fromString("x"))))
    )
    assertEquals(omitted, Right(()))

  test("system path (migrations/seeds) may create rows mid-lifecycle"):
    val r = Writer.validateBatchErrors(
      defs,
      TypedDb.detached(Map.empty),
      List(
        created(
          "t1",
          Map("title" -> Json.fromString("x"), "status" -> Json.fromString("Submitted"))
        )
      ),
      allowSystemEntities = true
    )
    assertEquals(r, Right(()))

  test("transitions are enforced even on the system path"):
    val r = Writer.validateBatchErrors(
      defs,
      TypedDb.detached(ticketState("Draft")),
      List(updated("t1", Map("status" -> Json.fromString("Approved")))),
      allowSystemEntities = true
    )
    assertEquals(codesOf(r), List("ILLEGAL_TRANSITION"))

  test("deletableFrom: delete refused outside the declared states, allowed inside"):
    val refused = Writer.validateBatchErrors(
      defs,
      TypedDb.detached(ticketState("Submitted")),
      List(deleted("t1"))
    )
    assertEquals(codesOf(refused), List("DELETE_FORBIDDEN_IN_STATE"))

    val ok = Writer.validateBatchErrors(
      defs,
      TypedDb.detached(ticketState("Rejected")),
      List(deleted("t1"))
    )
    assertEquals(ok, Right(()))

  test("intra-batch sequencing: create -> submit -> approve in one batch passes"):
    val batch = List(
      created("t1", Map("title" -> Json.fromString("x"), "status" -> Json.fromString("Draft"))),
      updated("t1", Map("status" -> Json.fromString("Submitted"))),
      updated("t1", Map("status" -> Json.fromString("Approved")))
    )
    assertEquals(Writer.validateBatchErrors(defs, TypedDb.detached(Map.empty), batch), Right(()))

  test("intra-batch sequencing: skipping an edge inside the batch is rejected"):
    val batch = List(
      created("t1", Map("title" -> Json.fromString("x"), "status" -> Json.fromString("Draft"))),
      updated("t1", Map("status" -> Json.fromString("Approved")))
    )
    assertEquals(
      codesOf(Writer.validateBatchErrors(defs, TypedDb.detached(Map.empty), batch)),
      List("ILLEGAL_TRANSITION")
    )

  test("rows with no workflow state: plain field updates pass, workflow-field writes are rejected"):
    val state: RawDb = Map(
      EntityName("ticket") -> Map(Ref("t1") -> Map("title" -> Json.fromString("old")))
    )
    // Touching unrelated fields is fine (boot is the gate that flags such rows).
    val title = Writer.validateBatchErrors(
      defs,
      TypedDb.detached(state),
      List(updated("t1", Map("title" -> Json.fromString("renamed"))))
    )
    assertEquals(title, Right(()))

    // Writing the workflow field from an unknown state would let a command jump straight to any
    // state — rejected outside the system (migration backfill) path.
    val status = Writer.validateBatchErrors(
      defs,
      TypedDb.detached(state),
      List(updated("t1", Map("status" -> Json.fromString("Approved"))))
    )
    assertEquals(codesOf(status), List("WORKFLOW_STATE_MISSING"))

    val backfill = Writer.validateBatchErrors(
      defs,
      TypedDb.detached(state),
      List(updated("t1", Map("status" -> Json.fromString("Submitted")))),
      allowSystemEntities = true
    )
    assertEquals(backfill, Right(()))

  test("transition labels must be earned: the patch must perform exactly the named edge"):
    def labelled(data: Map[String, Json], label: String): Event =
      Event.FieldUpdated(
        env("lbl"),
        EntityName("ticket"),
        Ref("t1"),
        data,
        Version(1),
        transition = Some(label)
      )

    // The honest case: label matches the edge actually taken.
    val honest = Writer.validateBatchErrors(
      defs,
      TypedDb.detached(ticketState("Draft")),
      List(labelled(Map("status" -> Json.fromString("Submitted")), "submit"))
    )
    assertEquals(honest, Right(()))

    // Spoof 1: right edge, wrong name — would fire the wrong OnTransition reactions.
    val wrongName = Writer.validateBatchErrors(
      defs,
      TypedDb.detached(ticketState("Draft")),
      List(labelled(Map("status" -> Json.fromString("Submitted")), "approve"))
    )
    assertEquals(codesOf(wrongName), List("INVALID_TRANSITION_LABEL"))

    // Spoof 2: label on a patch that never touches the workflow field (title rename
    // masquerading as an approval).
    val noField = Writer.validateBatchErrors(
      defs,
      TypedDb.detached(ticketState("Draft")),
      List(labelled(Map("title" -> Json.fromString("renamed")), "approve"))
    )
    assertEquals(codesOf(noField), List("INVALID_TRANSITION_LABEL"))

    // Spoof 3: label on an entity that declares no workflow at all.
    val plainDef = EntityDef[Json](
      name = EntityName("plain"),
      fields = Map("name" -> FieldDef.Str(required = true))
    )
    val plainState: RawDb =
      Map(EntityName("plain") -> Map(Ref("p1") -> Map("name" -> Json.fromString("x"))))
    val noWorkflow = Writer.validateBatchErrors(
      Map(plainDef.name -> plainDef),
      TypedDb.detached(plainState),
      List(
        Event.FieldUpdated(
          env("lbl-2"),
          EntityName("plain"),
          Ref("p1"),
          Map("name" -> Json.fromString("y")),
          Version(1),
          transition = Some("approve")
        )
      )
    )
    assertEquals(codesOf(noWorkflow), List("INVALID_TRANSITION_LABEL"))

    // Labels are validated for the system path too — migrations don't get to lie either.
    val systemSpoof = Writer.validateBatchErrors(
      defs,
      TypedDb.detached(ticketState("Draft")),
      List(labelled(Map("status" -> Json.fromString("Submitted")), "approve")),
      allowSystemEntities = true
    )
    assertEquals(codesOf(systemSpoof), List("INVALID_TRANSITION_LABEL"))

  // Parallel edges — several named transitions sharing one from -> to move

  private val bookingWf = WorkflowDef(
    field = "status",
    initial = "Pending",
    transitions = List(
      TransitionDef("confirm", "Pending", "Confirmed"),
      TransitionDef("customer-cancel", "Confirmed", "Cancelled"),
      TransitionDef("admin-cancel", "Confirmed", "Cancelled")
    ),
    terminal = Set("Cancelled")
  )

  private def bookingDefWith(workflow: WorkflowDef): EntityDef[Json] =
    EntityDef[Json](
      name = EntityName("booking"),
      fields = Map(
        "status" -> FieldDef.Enum(
          required = true,
          enumName = EnumName("BookingStatus"),
          values = List("Pending", "Confirmed", "Cancelled"),
          default = Some("Pending")
        )
      ),
      workflow = Some(workflow)
    )

  private val bookingDef = bookingDefWith(bookingWf)

  private val bookingDefs: Map[EntityName, EntityDef[?]] = Map(bookingDef.name -> bookingDef)

  private val confirmedBooking: RawDb =
    Map(
      EntityName("booking") -> Map(
        Ref("b1") -> Map("status" -> Json.fromString("Confirmed"))
      )
    )

  private def bookingCancel(label: Option[String]): Event =
    Event.FieldUpdated(
      env("cancel"),
      EntityName("booking"),
      Ref("b1"),
      Map("status" -> Json.fromString("Cancelled")),
      Version(1),
      transition = label
    )

  test("parallel edges: either label is accepted for the same from -> to move"):
    assertEquals(
      Writer.validateBatchErrors(
        bookingDefs,
        TypedDb.detached(confirmedBooking),
        List(bookingCancel(Some("customer-cancel")))
      ),
      Right(())
    )
    assertEquals(
      Writer.validateBatchErrors(
        bookingDefs,
        TypedDb.detached(confirmedBooking),
        List(bookingCancel(Some("admin-cancel")))
      ),
      Right(())
    )

  test("parallel edges: a label naming no declared edge for the move is rejected"):
    val r = Writer.validateBatchErrors(
      bookingDefs,
      TypedDb.detached(confirmedBooking),
      List(bookingCancel(Some("confirm")))
    )
    assertEquals(codesOf(r), List("INVALID_TRANSITION_LABEL"))
    val message = r.swap.toOption.toList.flatten.map(_.message).mkString
    assert(message.contains("customer-cancel"), message)
    assert(message.contains("admin-cancel"), message)

  test("parallel edges: an unlabelled patch performing the shared move is rejected"):
    val r = Writer.validateBatchErrors(
      bookingDefs,
      TypedDb.detached(confirmedBooking),
      List(bookingCancel(None))
    )
    assertEquals(codesOf(r), List("INVALID_TRANSITION_LABEL"))
    val message = r.swap.toOption.toList.flatten.map(_.message).mkString
    assert(message.contains("parallel transitions"), message)

  test("parallel edges: the unlabelled move is rejected on the system path too"):
    val r = Writer.validateBatchErrors(
      bookingDefs,
      TypedDb.detached(confirmedBooking),
      List(bookingCancel(None)),
      allowSystemEntities = true
    )
    assertEquals(codesOf(r), List("INVALID_TRANSITION_LABEL"))

  test("parallel edges on a lifecycle record report the lifecycle demand, not the ambiguity"):
    val lifecycleBooking = bookingDef.withRecordPolicy(
      EntityRecordPolicy(
        entity = bookingDef.name,
        kind = RecordKind.LifecycleRecord,
        lifecycleField = Some("status")
      )
    )
    val r = Writer.validateBatchErrors(
      Map(lifecycleBooking.name -> lifecycleBooking),
      TypedDb.detached(confirmedBooking),
      List(bookingCancel(None))
    )
    assertEquals(codesOf(r), List("INVALID_TRANSITION_LABEL"))
    val message = r.swap.toOption.toList.flatten.map(_.message).mkString
    assert(message.contains("lifecycle records must use"), message)

  test("multi-source edge overlapping a parallel one: ambiguity is per source state"):
    // `expire` covers Pending AND Confirmed; `admin-cancel` covers Confirmed only. So the move is
    // unambiguous from Pending and ambiguous from Confirmed.
    val multiSource = bookingDefWith(
      bookingWf.copy(transitions =
        List(
          TransitionDef("confirm", "Pending", "Confirmed"),
          TransitionDef("expire", "Pending", "Cancelled"),
          TransitionDef("expire", "Confirmed", "Cancelled"),
          TransitionDef("admin-cancel", "Confirmed", "Cancelled")
        )
      )
    )
    val defsWith = Map(multiSource.name -> multiSource)
    val pending: RawDb =
      Map(EntityName("booking") -> Map(Ref("b1") -> Map("status" -> Json.fromString("Pending"))))

    assertEquals(
      Writer.validateBatchErrors(defsWith, TypedDb.detached(pending), List(bookingCancel(None))),
      Right(())
    )
    assertEquals(
      codesOf(
        Writer.validateBatchErrors(
          defsWith,
          TypedDb.detached(confirmedBooking),
          List(bookingCancel(None))
        )
      ),
      List("INVALID_TRANSITION_LABEL")
    )
    // Labelled, the multi-source edge is legal from both.
    assertEquals(
      Writer.validateBatchErrors(
        defsWith,
        TypedDb.detached(pending),
        List(bookingCancel(Some("expire")))
      ),
      Right(())
    )
    assertEquals(
      Writer.validateBatchErrors(
        defsWith,
        TypedDb.detached(confirmedBooking),
        List(bookingCancel(Some("expire")))
      ),
      Right(())
    )

  test("a single edge still moves unlabelled — the label is only forced by ambiguity"):
    val pending: RawDb =
      Map(EntityName("booking") -> Map(Ref("b1") -> Map("status" -> Json.fromString("Pending"))))
    val r = Writer.validateBatchErrors(
      bookingDefs,
      TypedDb.detached(pending),
      List(
        Event.FieldUpdated(
          env("confirm"),
          EntityName("booking"),
          Ref("b1"),
          Map("status" -> Json.fromString("Confirmed")),
          Version(1)
        )
      )
    )
    assertEquals(r, Right(()))

  test("Transitions accepts parallel edges and keeps each one's access, guard and command"):
    import WorkflowFixtures.*
    val emptyDb = TypedDb.detached[Any](Map.empty)
    val machine = Booking.workflow

    assertEquals(
      machine.workflowDef.edgesFor("Confirmed", "Cancelled").map(_.name),
      List("customer-cancel", "admin-cancel")
    )
    assertEquals(
      machine.workflowDef.edgeNamed("Confirmed", "Cancelled", "admin-cancel").map(_.to),
      Some("Cancelled")
    )
    assertEquals(machine.workflowDef.edgeNamed("Confirmed", "Cancelled", "nope"), None)

    // Both edges are legal from `Confirmed`, but the guard tells them apart per row.
    def booking(ownerId: String): Booking =
      Booking(RefTo[Booking]("b1"), Instant.EPOCH, Instant.EPOCH, ownerId, BookingStatus.Confirmed)
    assertEquals(
      machine.enabled(booking("u-enabled"), testActor, emptyDb).map(_.name),
      List("customer-cancel", "admin-cancel")
    )
    assertEquals(
      machine.enabled(booking("someone-else"), testActor, emptyDb).map(_.name),
      List("admin-cancel")
    )

    // Parallel edges derive distinct wire commands and distinct audit labels.
    assertEquals(
      WorkflowCommands.commandName(EntityName("booking"), "customer-cancel").value,
      "BookingCustomerCancelCommand"
    )
    assertEquals(
      WorkflowCommands.commandName(EntityName("booking"), "admin-cancel").value,
      "BookingAdminCancelCommand"
    )
    val draft = Booking.adminCancel.draft(RefTo[Booking]("b1"))
    assertEquals(draft.asInstanceOf[EventDraft.FieldUpdated].transition, Some("admin-cancel"))

  test("a homonym of a declared edge cannot weaken the door: the declared policy wins"):
    import WorkflowFixtures.*
    // Same name, same edge, but re-spelled WITHOUT the ownership guard the companion declares.
    // Registering `BookingCustomerCancelCommand` from this would hand any logged-in user someone
    // else's booking, so the spec must read its policy from the machine, not from this value.
    val impostor = transition[Booking, BookingStatus](
      "customer-cancel",
      from = BookingStatus.Confirmed,
      to = BookingStatus.Cancelled
    )
    val db = TypedDb.detached[Any](
      Map(
        EntityName("booking") -> Map(
          Ref("b1") -> Map(
            "id" -> Json.fromString("b1"),
            "createdAt" -> Json.fromLong(0L),
            "updatedAt" -> Json.fromLong(0L),
            "ownerId" -> Json.fromString("someone-else"),
            "status" -> Json.fromString("Confirmed")
          )
        )
      )
    )
    val args = TransitionArgs(RefTo[Booking]("b1"))
    val notTheOwner =
      impostor.command.access.authorize(args, AccessCtx[Any, Any](testActor, db, ()))
    assertEquals(notTheOwner.map(_.code), List("FORBIDDEN"))

    // Positive control: the declared guard still lets the owner through.
    val ownerActor = testActor.map(user => user.copy(id = RefTo[User]("owner-1")))
    val ownedDb = TypedDb.detached[Any](
      Map(
        EntityName("booking") -> Map(
          Ref("b1") -> Map(
            "id" -> Json.fromString("b1"),
            "createdAt" -> Json.fromLong(0L),
            "updatedAt" -> Json.fromLong(0L),
            "ownerId" -> Json.fromString("owner-1"),
            "status" -> Json.fromString("Confirmed")
          )
        )
      )
    )
    assertEquals(
      impostor.command.access.authorize(args, AccessCtx[Any, Any](ownerActor, ownedDb, ())),
      Nil
    )

  test("draft rejects a transition that is not part of the entity's declared workflow"):
    import WorkflowFixtures.*
    val foreign = transition[Booking, BookingStatus](
      "sneak",
      from = BookingStatus.Pending,
      to = BookingStatus.Cancelled
    )
    val ex = intercept[IllegalArgumentException] {
      foreign.draft(RefTo[Booking]("b1"))
    }
    assert(ex.getMessage.contains("not part of booking's declared workflow"), ex.getMessage)

  test("draft rejects a homonym transition whose edge differs from the declared one"):
    import WorkflowFixtures.*
    val homonym = transition[Booking, BookingStatus](
      "admin-cancel",
      from = BookingStatus.Pending,
      to = BookingStatus.Cancelled
    )
    val ex = intercept[IllegalArgumentException] {
      homonym.draft(RefTo[Booking]("b1"))
    }
    assert(ex.getMessage.contains("admin-cancel"), ex.getMessage)
    assert(ex.getMessage.contains("Pending -> Cancelled"), ex.getMessage)

  // Transitions DSL — construction checks + derives pickup

  test("derives MarcelEntity picks up the companion workflow declaration"):
    val ed = MarcelEntity.of[WorkflowFixtures.Ticket]
    assertEquals(
      ed.workflow,
      Some(
        WorkflowDef(
          field = "status",
          initial = "Draft",
          transitions = List(
            TransitionDef("submit", "Draft", "Submitted"),
            TransitionDef("approve", "Submitted", "Approved"),
            TransitionDef("reject", "Submitted", "Rejected")
          ),
          terminal = Set("Approved", "Rejected"),
          deletableFrom = None
        )
      )
    )

  test("entities without a companion workflow get workflow = None"):
    assertEquals(MarcelEntity.of[WorkflowFixtures.Plain].workflow, None)

  test("Transitions rejects duplicate transition names"):
    import WorkflowFixtures.TicketStatus
    val ex = intercept[IllegalArgumentException] {
      Transitions[WorkflowFixtures.Ticket, TicketStatus](_.status)(
        initial = TicketStatus.Draft,
        transition("go", from = TicketStatus.Draft, to = TicketStatus.Submitted),
        transition("go", from = TicketStatus.Submitted, to = TicketStatus.Approved),
        transition("reject", from = TicketStatus.Submitted, to = TicketStatus.Rejected)
      )(terminal = Set(TicketStatus.Approved, TicketStatus.Rejected))
    }
    assert(ex.getMessage.contains("duplicate transition names"), ex.getMessage)

  test("Transitions rejects a logical transition with no source states"):
    import WorkflowFixtures.TicketStatus
    val ex = intercept[IllegalArgumentException] {
      Transitions[WorkflowFixtures.Ticket, TicketStatus](_.status)(
        initial = TicketStatus.Draft,
        transition("finish", from = List.empty[TicketStatus], to = TicketStatus.Approved)
      )(terminal = Set(TicketStatus.Approved))
    }
    assert(ex.getMessage.contains("at least one source state"), ex.getMessage)

  test("reserved transition command names normalize kebab transition ids"):
    assertEquals(
      WorkflowCommands.commandName(EntityName("ticket"), "send-2fa").value,
      "TicketSend2faCommand"
    )

  test("Transitions rejects outgoing edges from terminal states"):
    import WorkflowFixtures.TicketStatus
    val ex = intercept[IllegalArgumentException] {
      Transitions[WorkflowFixtures.Ticket, TicketStatus](_.status)(
        initial = TicketStatus.Draft,
        transition("submit", from = TicketStatus.Draft, to = TicketStatus.Submitted),
        transition("approve", from = TicketStatus.Submitted, to = TicketStatus.Approved),
        transition("reopen", from = TicketStatus.Approved, to = TicketStatus.Draft),
        transition("reject", from = TicketStatus.Submitted, to = TicketStatus.Rejected)
      )(terminal = Set(TicketStatus.Approved, TicketStatus.Rejected))
    }
    assert(ex.getMessage.contains("terminal states cannot have outgoing"), ex.getMessage)

  test("Transitions rejects enum cases the machine never mentions"):
    import WorkflowFixtures.TicketStatus
    val ex = intercept[IllegalArgumentException] {
      Transitions[WorkflowFixtures.Ticket, TicketStatus](_.status)(
        initial = TicketStatus.Draft,
        transition("submit", from = TicketStatus.Draft, to = TicketStatus.Submitted),
        transition("approve", from = TicketStatus.Submitted, to = TicketStatus.Approved)
      )(terminal = Set(TicketStatus.Approved))
    }
    assert(ex.getMessage.contains("play no role"), ex.getMessage)

  // Anonymous access is banned on transitions — a transition command authorizes
  // by id alone, so an anon-reachable rule would be a bearer-of-id hole (AGQ-007)

  private def machineWithSubmitAccess(
      access: AccessRule[Any, Any, WorkflowFixtures.Ticket, Any]
  ): Transitions[WorkflowFixtures.Ticket, WorkflowFixtures.TicketStatus] =
    import WorkflowFixtures.TicketStatus
    Transitions[WorkflowFixtures.Ticket, TicketStatus](_.status)(
      initial = TicketStatus.Draft,
      transition(
        "submit",
        from = TicketStatus.Draft,
        to = TicketStatus.Submitted,
        access = access,
        guard = Transitions.noGuard
      ),
      transition("approve", from = TicketStatus.Submitted, to = TicketStatus.Approved),
      transition("reject", from = TicketStatus.Submitted, to = TicketStatus.Rejected)
    )(terminal = Set(TicketStatus.Approved, TicketStatus.Rejected))

  test("Transitions rejects an anonymously reachable transition (AccessRule.public)"):
    val ex = intercept[IllegalArgumentException] {
      machineWithSubmitAccess(AccessRule.public)
    }
    assert(ex.getMessage.contains("anonymously"), ex.getMessage)
    assert(ex.getMessage.contains("'submit'"), ex.getMessage)
    assert(ex.getMessage.contains("custom command"), ex.getMessage)

  test("the ban survives combinators: public.and(customRule) also fails construction"):
    // A constructor-only marker would see the `and` wrapper, not `public`, and slip through —
    // `anonReachable` is propagated through combinators precisely so this path stays closed.
    val custom: AccessRule[Any, Any, WorkflowFixtures.Ticket, Unit] =
      AccessRule((_, _) => Nil)
    val ex = intercept[IllegalArgumentException] {
      machineWithSubmitAccess(AccessRule.public.and(custom))
    }
    assert(ex.getMessage.contains("anonymously"), ex.getMessage)

  test("the ban survives combinators: authenticated.or(public) also fails construction"):
    val ex = intercept[IllegalArgumentException] {
      machineWithSubmitAccess(
        AccessRule.authenticated[Any, WorkflowFixtures.Ticket].or(AccessRule.public)
      )
    }
    assert(ex.getMessage.contains("anonymously"), ex.getMessage)

  test("a custom rule is conservatively anon-reachable and rejected on a transition"):
    val custom: AccessRule[Any, Any, WorkflowFixtures.Ticket, Unit] =
      AccessRule((_, ctx) => if ctx.actor.isDefined then Nil else List(loginError))
    val ex = intercept[IllegalArgumentException] {
      machineWithSubmitAccess(custom)
    }
    assert(ex.getMessage.contains("anonymously"), ex.getMessage)

  test("non-anon rules stay legal on transitions: authenticated and authenticated.or(deny)"):
    // Positive control — the ban must not over-reject the rules transitions are meant to carry.
    val _ = machineWithSubmitAccess(AccessRule.authenticated)
    val _ = machineWithSubmitAccess(
      AccessRule
        .authenticated[Any, WorkflowFixtures.Ticket]
        .or(
          AccessRule.deny()
        )
    )

  private def loginError: OperationError =
    OperationError.Permission("REQUIRES_LOGIN", TestMessages.text("login required"))

  // Client affordances — enabled transitions per row + actor

  // Transitions default to `AccessRule.authenticated` (anonymous access is banned), so `enabled`
  // needs a logged-in actor to return anything at all.
  private val testActor = Some(
    User(
      id = RefTo[User]("u-enabled"),
      createdAt = Instant.EPOCH,
      updatedAt = Instant.EPOCH,
      email = Email.unsafe("u-enabled@example.com"),
      isActive = true,
      scopes = PermissionScopes.empty
    )
  )

  test("enabled returns only the legal next transitions for the row's state and actor"):
    import WorkflowFixtures.*
    val emptyDb = TypedDb.detached[Any](Map.empty)
    val actor = Some(
      User(
        id = RefTo[User]("u1"),
        createdAt = Instant.EPOCH,
        updatedAt = Instant.EPOCH,
        email = Email.unsafe("u1@example.com"),
        isActive = true,
        scopes = PermissionScopes.empty
      )
    )
    def ticket(status: TicketStatus): Ticket =
      Ticket(RefTo[Ticket]("t1"), Instant.EPOCH, Instant.EPOCH, "x", status)

    // Default access is `authenticated`: anonymous viewers get no actions at all.
    assertEquals(Ticket.workflow.enabled(ticket(TicketStatus.Draft), None, emptyDb), Nil)
    assertEquals(
      Ticket.workflow.enabled(ticket(TicketStatus.Draft), actor, emptyDb).map(_.name),
      List("submit")
    )
    assertEquals(
      Ticket.workflow.enabled(ticket(TicketStatus.Submitted), actor, emptyDb).map(_.name),
      List("approve", "reject")
    )
    // Terminal rows have no outgoing edges by construction.
    assertEquals(Ticket.workflow.enabled(ticket(TicketStatus.Approved), actor, emptyDb), Nil)

  test("enabled applies per-transition guards on the row"):
    import WorkflowFixtures.*
    val emptyDb = TypedDb.detached[Any](Map.empty)
    val guarded = Transitions[Ticket, TicketStatus](_.status)(
      initial = TicketStatus.Draft,
      transition(
        "submit",
        from = TicketStatus.Draft,
        to = TicketStatus.Submitted,
        guard = (t, _) => t.title == "mine"
      ),
      transition("approve", from = TicketStatus.Submitted, to = TicketStatus.Approved),
      transition("reject", from = TicketStatus.Submitted, to = TicketStatus.Rejected)
    )(terminal = Set(TicketStatus.Approved, TicketStatus.Rejected))

    def ticket(title: String): Ticket =
      Ticket(RefTo[Ticket]("t1"), Instant.EPOCH, Instant.EPOCH, title, TicketStatus.Draft)

    assertEquals(guarded.enabled(ticket("mine"), testActor, emptyDb).map(_.name), List("submit"))
    assertEquals(guarded.enabled(ticket("other"), testActor, emptyDb), Nil)

  test("enabled exposes one multi-source transition from every allowed source"):
    import WorkflowFixtures.*
    val emptyDb = TypedDb.detached[Any](Map.empty)
    val machine = Transitions[Ticket, TicketStatus](_.status)(
      initial = TicketStatus.Draft,
      transition("submit", from = TicketStatus.Draft, to = TicketStatus.Submitted),
      transition(
        "finish",
        from = List(TicketStatus.Submitted, TicketStatus.Rejected),
        to = TicketStatus.Approved
      )
    )(terminal = Set(TicketStatus.Approved))
    def ticket(status: TicketStatus): Ticket =
      Ticket(RefTo[Ticket]("t1"), Instant.EPOCH, Instant.EPOCH, "x", status)

    assertEquals(
      machine.enabled(ticket(TicketStatus.Submitted), testActor, emptyDb).map(_.name),
      List("finish")
    )
    assertEquals(
      machine.enabled(ticket(TicketStatus.Rejected), testActor, emptyDb).map(_.name),
      List("finish")
    )
    assertEquals(machine.workflowDef.transitions.count(_.name == "finish"), 2)

  // Event codec — transition survives the log round-trip

  test("FieldUpdated.transition round-trips through the event codec; absent key decodes to None"):
    import io.circe.syntax.*
    val ev: Event = Event.FieldUpdated(
      env("e1"),
      EntityName("ticket"),
      Ref("t1"),
      Map("status" -> Json.fromString("Submitted")),
      Version(1),
      transition = Some("submit")
    )
    val json = ev.asJson
    assertEquals(json.hcursor.get[String]("transition").toOption, Some("submit"))
    assertEquals(summon[io.circe.Decoder[Event]].decodeJson(json), Right(ev))

    // A plain update omits the key entirely (lean log lines) and decodes back to None.
    val plain: Event = Event.FieldUpdated(
      env("e2"),
      EntityName("ticket"),
      Ref("t1"),
      Map("title" -> Json.fromString("x")),
      Version(1)
    )
    val plainJson = plain.asJson
    assert(plainJson.hcursor.downField("transition").failed, "transition key should be absent")
    assertEquals(summon[io.circe.Decoder[Event]].decodeJson(plainJson), Right(plain))

  test("EventDraft.FieldUpdated.transition round-trips through the draft codec"):
    import io.circe.syntax.*
    val draft: EventDraft = EventDraft.FieldUpdated(
      EntityName("ticket"),
      Ref("t1"),
      Map("status" -> Json.fromString("Submitted")),
      transition = Some("submit")
    )
    assertEquals(
      summon[io.circe.Decoder[EventDraft]].decodeJson(draft.asJson),
      Right(draft)
    )

  // Boot backstop — Workflow.validateState

  test("validateState flags rows sitting in states the machine never mentions"):
    val state: RawDb = Map(
      EntityName("ticket") -> Map(
        Ref("t1") -> Map("title" -> Json.fromString("x"), "status" -> Json.fromString("Limbo"))
      )
    )
    Workflow.validateState(defs, state) match
      case Left(msg) => assert(msg.contains("Limbo"), msg)
      case Right(()) => fail("expected validateState to flag the unmentioned state")

  test("validateState flags rows missing the workflow field entirely"):
    val state: RawDb = Map(
      EntityName("ticket") -> Map(Ref("t1") -> Map("title" -> Json.fromString("old")))
    )
    Workflow.validateState(defs, state) match
      case Left(msg) => assert(msg.contains("missing 'status'"), msg)
      case Right(()) => fail("expected validateState to flag the missing workflow field")

  test("validateState flags an enum default contradicting the initial state"):
    val badDefault = EntityDef[Json](
      name = EntityName("ticket"),
      fields = Map(
        "status" -> FieldDef.Enum(
          required = true,
          enumName = EnumName("DocStatus"),
          values = statusValues,
          default = Some("Submitted")
        )
      ),
      workflow = Some(wf)
    )
    Workflow.validateState(Map(badDefault.name -> badDefault), Map.empty) match
      case Left(msg) => assert(msg.contains("contradicts"), msg)
      case Right(()) => fail("expected validateState to flag the default mismatch")

  test("validateState flags workflow states missing from the enum field values"):
    val narrowEnum = EntityDef[Json](
      name = EntityName("ticket"),
      fields = Map(
        "status" -> FieldDef
          .Enum(
            required = true,
            enumName = EnumName("DocStatus"),
            values = List("Draft", "Submitted")
          )
      ),
      workflow = Some(wf)
    )
    Workflow.validateState(Map(narrowEnum.name -> narrowEnum), Map.empty) match
      case Left(msg) => assert(msg.contains("not values"), msg)
      case Right(()) => fail("expected validateState to flag unknown states")

  test("validateState passes a coherent declaration and conforming rows"):
    assertEquals(Workflow.validateState(defs, ticketState("Submitted")), Right(()))

  // WorkflowDef.endpointsOf — the wire-level identity of a named edge

  test("endpointsOf returns the single source and target of a plain edge"):
    assertEquals(wf.endpointsOf("submit"), (Set("Draft"), Set("Submitted")))

  test("endpointsOf returns empty sets for a name that declares no edge"):
    assertEquals(wf.endpointsOf("teleport"), (Set.empty[String], Set.empty[String]))

  test("endpointsOf unions every source of a multi-source transition"):
    val multiSource = WorkflowDef(
      field = "status",
      initial = "Draft",
      transitions = List(
        TransitionDef("submit", "Draft", "Submitted"),
        TransitionDef("finish", "Submitted", "Approved"),
        TransitionDef("finish", "Rejected", "Approved")
      ),
      terminal = Set("Approved")
    )
    assertEquals(multiSource.endpointsOf("finish"), (Set("Submitted", "Rejected"), Set("Approved")))

  test("endpointsOf keeps parallel edges apart: each name reports only its own move"):
    import WorkflowFixtures.*
    val bookingWf = Booking.workflow.workflowDef
    assertEquals(bookingWf.endpointsOf("customer-cancel"), (Set("Confirmed"), Set("Cancelled")))
    assertEquals(bookingWf.endpointsOf("admin-cancel"), (Set("Confirmed"), Set("Cancelled")))
    assertEquals(bookingWf.endpointsOf("confirm"), (Set("Pending"), Set("Confirmed")))

  test("endpointsOf surfaces several targets when one name is declared inconsistently"):
    // Not a legal declaration — the point is that endpointsOf REPORTS the divergence instead of
    // collapsing it, which is what lets `declarationError` reject the transition value.
    val inconsistent = WorkflowDef(
      field = "status",
      initial = "A",
      transitions = List(TransitionDef("odd", "A", "B"), TransitionDef("odd", "A", "C")),
      terminal = Set("B", "C")
    )
    assertEquals(inconsistent.endpointsOf("odd"), (Set("A"), Set("B", "C")))

  // WorkflowCommands.declarationError — does this transition VALUE belong to that machine?

  test("declarationError: an entity with no workflow rejects every transition"):
    assertEquals(
      WorkflowCommands
        .declarationError(EntityName("plain"), None, "submit", List("Draft"), "Submitted"),
      Some("plain declares no workflow, so transition 'submit' cannot belong to it")
    )

  test("declarationError: a transition matching the declared edge is accepted"):
    assertEquals(
      WorkflowCommands.declarationError(
        EntityName("ticket"),
        Some(wf),
        "approve",
        List("Submitted"),
        "Approved"
      ),
      None
    )

  test("declarationError: source order and duplicates do not matter (the identity is a set)"):
    val multiSource = WorkflowDef(
      field = "status",
      initial = "Draft",
      transitions = List(
        TransitionDef("finish", "Submitted", "Approved"),
        TransitionDef("finish", "Rejected", "Approved")
      ),
      terminal = Set("Approved")
    )
    assertEquals(
      WorkflowCommands.declarationError(
        EntityName("ticket"),
        Some(multiSource),
        "finish",
        List("Rejected", "Submitted", "Rejected"),
        "Approved"
      ),
      None
    )

  test(
    "declarationError: a homonym with a different source is rejected and lists the declarations"
  ):
    WorkflowCommands.declarationError(
      EntityName("ticket"),
      Some(wf),
      "approve",
      List("Draft"),
      "Approved"
    ) match
      case None => fail("expected the re-sourced homonym to be rejected")
      case Some(message) =>
        assertEquals(
          message,
          "transition 'approve' (Draft -> Approved) is not part of ticket's declared workflow — " +
            "declared: approve (Submitted -> Approved), reject (Submitted -> Rejected), " +
            "submit (Draft -> Submitted)"
        )

  test("declarationError: a homonym with a different target is rejected"):
    WorkflowCommands.declarationError(
      EntityName("ticket"),
      Some(wf),
      "approve",
      List("Submitted"),
      "Rejected"
    ) match
      case None => fail("expected the re-targeted homonym to be rejected")
      case Some(message) => assert(message.contains("(Submitted -> Rejected)"), message)

  test("declarationError: a name the workflow never declares is rejected"):
    WorkflowCommands.declarationError(
      EntityName("ticket"),
      Some(wf),
      "teleport",
      List("Draft"),
      "Approved"
    ) match
      case None => fail("expected the undeclared name to be rejected")
      case Some(message) => assert(message.contains("transition 'teleport'"), message)

  test("declarationError: a transition missing one of the declared sources is rejected"):
    val multiSource = WorkflowDef(
      field = "status",
      initial = "Draft",
      transitions = List(
        TransitionDef("finish", "Submitted", "Approved"),
        TransitionDef("finish", "Rejected", "Approved")
      ),
      terminal = Set("Approved")
    )
    WorkflowCommands.declarationError(
      EntityName("ticket"),
      Some(multiSource),
      "finish",
      List("Submitted"),
      "Approved"
    ) match
      case None => fail("expected the narrowed source set to be rejected")
      case Some(message) =>
        assert(message.contains("finish (Submitted/Rejected -> Approved)"), message)

  // WorkflowCommands.draftFor / specFor — called directly, not through `.draft` / `.command`

  private def bookingDb(status: String, ownerId: String): TypedDb[Any] =
    TypedDb.detached[Any](
      Map(
        EntityName("booking") -> Map(
          Ref("b1") -> Map(
            "id" -> Json.fromString("b1"),
            "createdAt" -> Json.fromLong(0L),
            "updatedAt" -> Json.fromLong(0L),
            "ownerId" -> Json.fromString(ownerId),
            "status" -> Json.fromString(status)
          )
        )
      )
    )

  test("draftFor writes the workflow field to the target state and labels the edge"):
    import WorkflowFixtures.*
    val bookingDef = MarcelEntity.of[Booking]
    assertEquals(
      WorkflowCommands
        .draftFor(bookingDef, Booking.workflow, Booking.confirm, RefTo[Booking]("b1")),
      EventDraft.FieldUpdated(
        EntityName("booking"),
        Ref("b1"),
        Map("status" -> Json.fromString("Confirmed")),
        transition = Some("confirm")
      )
    )

  test("draftFor labels parallel edges distinctly even though the move is identical"):
    import WorkflowFixtures.*
    val bookingDef = MarcelEntity.of[Booking]
    val ref = RefTo[Booking]("b1")
    val customer =
      WorkflowCommands.draftFor(bookingDef, Booking.workflow, Booking.customerCancel, ref)
    val admin = WorkflowCommands.draftFor(bookingDef, Booking.workflow, Booking.adminCancel, ref)
    assertEquals(
      customer,
      EventDraft.FieldUpdated(
        EntityName("booking"),
        Ref("b1"),
        Map("status" -> Json.fromString("Cancelled")),
        transition = Some("customer-cancel")
      )
    )
    assertEquals(
      admin,
      EventDraft.FieldUpdated(
        EntityName("booking"),
        Ref("b1"),
        Map("status" -> Json.fromString("Cancelled")),
        transition = Some("admin-cancel")
      )
    )

  test("draftFor refuses a transition value the state machine never declared"):
    import WorkflowFixtures.*
    val foreign = transition[Booking, BookingStatus](
      "sneak",
      from = BookingStatus.Pending,
      to = BookingStatus.Cancelled
    )
    val ex = intercept[IllegalArgumentException] {
      WorkflowCommands.draftFor(
        MarcelEntity.of[Booking],
        Booking.workflow,
        foreign,
        RefTo[Booking]("b1")
      )
    }
    assert(ex.getMessage.contains("not part of booking's declared workflow"), ex.getMessage)

  test("specFor registers under the reserved wire name for the edge"):
    import WorkflowFixtures.*
    val spec = WorkflowCommands.specFor(MarcelEntity.of[Booking], Booking.workflow, Booking.confirm)
    assertEquals(spec.name, CommandName("BookingConfirmCommand"))

  test("specFor.validate accepts a row sitting in a declared source state"):
    import WorkflowFixtures.*
    val spec = WorkflowCommands.specFor(MarcelEntity.of[Booking], Booking.workflow, Booking.confirm)
    assertEquals(
      spec.validate(
        TransitionArgs(RefTo[Booking]("b1")),
        bookingDb("Pending", "owner-1"),
        SystemClock
      ),
      Nil
    )

  test("specFor.validate reports NOT_FOUND for a missing row, naming the entity and ref"):
    import WorkflowFixtures.*
    val spec = WorkflowCommands.specFor(MarcelEntity.of[Booking], Booking.workflow, Booking.confirm)
    assertEquals(
      spec.validate(
        TransitionArgs(RefTo[Booking]("gone")),
        bookingDb("Pending", "owner-1"),
        SystemClock
      ),
      List(
        OperationError.Reference(
          EntityName("booking"),
          Ref("gone"),
          "NOT_FOUND",
          Message(FrameworkCopy.entityNotFound, "entity" -> "booking")
        )
      )
    )

  test("specFor.validate reports ILLEGAL_TRANSITION listing the states the edge accepts"):
    import WorkflowFixtures.*
    val spec = WorkflowCommands.specFor(MarcelEntity.of[Booking], Booking.workflow, Booking.confirm)
    assertEquals(
      spec.validate(
        TransitionArgs(RefTo[Booking]("b1")),
        bookingDb("Cancelled", "owner-1"),
        SystemClock
      ),
      List(
        OperationError.Conflict(
          Some("status"),
          "ILLEGAL_TRANSITION",
          Message(
            FrameworkCopy.transitionIllegalFromState,
            "transition" -> "confirm",
            "entity" -> "booking",
            "state" -> "Cancelled",
            "allowed" -> "Pending"
          )
        )
      )
    )

  test("specFor.validate reports WORKFLOW_STATE_MISSING when the row carries no state"):
    import WorkflowFixtures.*
    val spec = WorkflowCommands.specFor(MarcelEntity.of[Booking], Booking.workflow, Booking.confirm)
    val stateless = TypedDb.detached[Any](
      Map(
        EntityName("booking") -> Map(
          Ref("b1") -> Map(
            "id" -> Json.fromString("b1"),
            "createdAt" -> Json.fromLong(0L),
            "updatedAt" -> Json.fromLong(0L),
            "ownerId" -> Json.fromString("owner-1")
          )
        )
      )
    )
    assertEquals(
      spec.validate(TransitionArgs(RefTo[Booking]("b1")), stateless, SystemClock),
      List(
        OperationError.Conflict(
          Some("status"),
          "WORKFLOW_STATE_MISSING",
          Message(FrameworkCopy.workflowStateMissing, "entity" -> "booking")
        )
      )
    )
    FrameworkCatalog.assertRenders(
      OperationError.message(
        spec.validate(TransitionArgs(RefTo[Booking]("b1")), stateless, SystemClock).head
      ),
      "booking has no current workflow state",
      "booking não tem estado de workflow atual"
    )

  test("every transition-command rejection renders in English and in pt-BR"):
    // The four sentences a transition command can produce, each with the transition and entity
    // names substituted into it — the check the `Message` values above cannot make on their own.
    import WorkflowFixtures.*
    val confirm = WorkflowCommands.specFor(
      MarcelEntity.of[Booking],
      Booking.workflow,
      Booking.confirm
    )
    val cancel = WorkflowCommands.specFor(
      MarcelEntity.of[Booking],
      Booking.workflow,
      Booking.customerCancel
    )
    val db = bookingDb("Cancelled", "owner-1")
    val notFound = confirm
      .validate(TransitionArgs(RefTo[Booking]("gone")), db, SystemClock)
      .headOption
      .getOrElse(fail("expected NOT_FOUND"))
    FrameworkCatalog.assertRenders(
      OperationError.message(notFound),
      "booking not found",
      "booking não encontrado(a)"
    )
    val illegal = confirm
      .validate(TransitionArgs(RefTo[Booking]("b1")), db, SystemClock)
      .headOption
      .getOrElse(fail("expected ILLEGAL_TRANSITION"))
    FrameworkCatalog.assertRenders(
      OperationError.message(illegal),
      "Cannot confirm a booking in state 'Cancelled' (it must be one of Pending)",
      "Não dá para confirm um(a) booking no estado 'Cancelled' (precisa ser um destes: Pending)"
    )
    val forbidden = cancel.access
      .authorize(
        TransitionArgs(RefTo[Booking]("b1")),
        AccessCtx[Any, Any](testActor, bookingDb("Confirmed", "someone-else"), ())
      )
      .headOption
      .getOrElse(fail("expected FORBIDDEN"))
    FrameworkCatalog.assertRenders(
      OperationError.message(forbidden),
      "You are not allowed to customer-cancel this booking.",
      "Você não pode customer-cancel este(a) booking."
    )

  test("specFor.access stays silent on a missing row so validate can report NOT_FOUND"):
    import WorkflowFixtures.*
    val spec = WorkflowCommands.specFor(MarcelEntity.of[Booking], Booking.workflow, Booking.confirm)
    val db = bookingDb("Pending", "owner-1")
    assertEquals(
      spec.access
        .authorize(TransitionArgs(RefTo[Booking]("gone")), AccessCtx[Any, Any](testActor, db, ())),
      Nil
    )

  test("specFor.access rejects with FORBIDDEN when the declared guard fails on the row"):
    import WorkflowFixtures.*
    val spec =
      WorkflowCommands.specFor(MarcelEntity.of[Booking], Booking.workflow, Booking.customerCancel)
    val db = bookingDb("Confirmed", "someone-else")
    assertEquals(
      spec.access
        .authorize(TransitionArgs(RefTo[Booking]("b1")), AccessCtx[Any, Any](testActor, db, ())),
      List(
        OperationError.Permission(
          "FORBIDDEN",
          Message(
            FrameworkCopy.transitionForbidden,
            "transition" -> "customer-cancel",
            "entity" -> "booking"
          )
        )
      )
    )

  test("specFor.access admits the actor the declared guard accepts"):
    import WorkflowFixtures.*
    val spec =
      WorkflowCommands.specFor(MarcelEntity.of[Booking], Booking.workflow, Booking.customerCancel)
    val db = bookingDb("Confirmed", "u-enabled")
    assertEquals(
      spec.access
        .authorize(TransitionArgs(RefTo[Booking]("b1")), AccessCtx[Any, Any](testActor, db, ())),
      Nil
    )

  test("specFor.optimisticHint previews exactly the draft draftFor would persist"):
    import WorkflowFixtures.*
    val bookingDef = MarcelEntity.of[Booking]
    val spec = WorkflowCommands.specFor(bookingDef, Booking.workflow, Booking.confirm)
    val ref = RefTo[Booking]("b1")
    assertEquals(
      spec.optimisticHint(TransitionArgs(ref), bookingDb("Pending", "owner-1")),
      List(WorkflowCommands.draftFor(bookingDef, Booking.workflow, Booking.confirm, ref))
    )

  test("specFor refuses a transition value the state machine never declared"):
    import WorkflowFixtures.*
    val foreign = transition[Booking, BookingStatus](
      "sneak",
      from = BookingStatus.Pending,
      to = BookingStatus.Cancelled
    )
    val ex = intercept[IllegalArgumentException] {
      WorkflowCommands.specFor(MarcelEntity.of[Booking], Booking.workflow, foreign)
    }
    assert(ex.getMessage.contains("not part of booking's declared workflow"), ex.getMessage)

object WorkflowFixtures:

  enum TicketStatus derives EnumCodec:
    case Draft, Submitted, Approved, Rejected

  case class Ticket(
      id: RefTo[Ticket],
      createdAt: Instant,
      updatedAt: Instant,
      title: String,
      status: TicketStatus
  ) extends Entity[Ticket] derives MarcelCodec, MarcelEntity

  object Ticket extends MarcelEntityCompanion[Ticket]:
    given workflow: Transitions[Ticket, TicketStatus] =
      Transitions[Ticket, TicketStatus](_.status)(
        initial = TicketStatus.Draft,
        transition("submit", from = TicketStatus.Draft, to = TicketStatus.Submitted),
        transition("approve", from = TicketStatus.Submitted, to = TicketStatus.Approved),
        transition("reject", from = TicketStatus.Submitted, to = TicketStatus.Rejected)
      )(terminal = Set(TicketStatus.Approved, TicketStatus.Rejected))

  enum BookingStatus derives EnumCodec:
    case Pending, Confirmed, Cancelled

  case class Booking(
      id: RefTo[Booking],
      createdAt: Instant,
      updatedAt: Instant,
      ownerId: String,
      status: BookingStatus
  ) extends Entity[Booking] derives MarcelCodec, MarcelEntity

  /** Parallel edges: one `Confirmed -> Cancelled` move declared twice, because cancelling as the
    * customer who owns the booking and cancelling as an admin are different doors.
    */
  object Booking extends MarcelEntityCompanion[Booking]:
    val confirm = transition[Booking, BookingStatus](
      "confirm",
      from = BookingStatus.Pending,
      to = BookingStatus.Confirmed
    )
    val customerCancel = transition[Booking, BookingStatus](
      "customer-cancel",
      from = BookingStatus.Confirmed,
      to = BookingStatus.Cancelled,
      guard = (booking, ctx) => ctx.actor.exists(_.id.value == booking.ownerId)
    )
    val adminCancel = transition[Booking, BookingStatus](
      "admin-cancel",
      from = BookingStatus.Confirmed,
      to = BookingStatus.Cancelled
    )

    given workflow: Transitions[Booking, BookingStatus] =
      Transitions[Booking, BookingStatus](_.status)(
        initial = BookingStatus.Pending,
        confirm,
        customerCancel,
        adminCancel
      )(terminal = Set(BookingStatus.Cancelled))

  case class Plain(
      id: RefTo[Plain],
      createdAt: Instant,
      updatedAt: Instant,
      name: String
  ) extends Entity[Plain] derives MarcelCodec, MarcelEntity

  object Plain extends MarcelEntityCompanion[Plain]
