package marcel.cli.contract.model

import cats.data.{NonEmptyList, NonEmptySet}
import marcel.policy.PermissionScope
import marcel.appaccess.{
  AccessPolicy,
  AdmissionRoles,
  ApprovalAuthority,
  DeclaredAccess,
  EntryPolicy,
  ManagementReach,
  PeopleAuthority,
  PeopleGrants
}
import marcel.cli.contract.*
import marcel.cli.report.*
import munit.FunSuite

/** Each reference kind reports its own dangling names. */
final class ContractReferencesSpec extends FunSuite:
  import ContractFixtures.*

  private def unknown(document: ContractDocument): List[(DiagnosticCode, String)] =
    ContractReferences.resolve(document) match
      case Left(issues) => issues.toList.map(issue => issue.code -> issue.path)
      case Right(_) => Nil

  private def withCases(cases: UseCase*): ContractDocument =
    valid.copy(domains = List(Domain("extra", None, None, cases.toList, Nil, Nil)))

  private val page = UseCase.Navigation(
    "home",
    "Home",
    "HomePage",
    route = "/"
  )

  test("a contract whose references all resolve yields its references") {
    assert(ContractReferences.resolve(valid).isRight)
  }

  test("each global kind reports its own code at the referencing path") {
    val document = withCases(
      page.copy(
        shows = List("ghost"),
        triggers = List("no-command"),
        uses = List("no-query"),
        rules = List("no-rule"),
        access = Access.Scoped(NonEmptyList.of("no-role"))
      )
    )
    assertEquals(
      unknown(document),
      List(
        ContractCode.UnknownRoleRef -> "domains[0].cases[0].access.roles",
        ContractCode.UnknownRuleRef -> "domains[0].cases[0].rules",
        ContractCode.UnknownEntityRef -> "domains[0].cases[0].shows",
        ContractCode.UnknownCommandRef -> "domains[0].cases[0].triggers",
        ContractCode.UnknownQueryRef -> "domains[0].cases[0].uses"
      )
    )
  }

  test("a page naming a use case of the other kind is misfiled, not unknown") {
    val query = UseCase.ExternalQuery(
      "list-invoices",
      "List invoices",
      "ListInvoicesQuery",
      result = ValueShape.Bool
    )
    val document = withCases(
      page.copy(triggers = List("list-invoices"), uses = List("open-invoice")),
      query
    )
    val withCommand = document.copy(domains = valid.domains ++ document.domains)
    assertEquals(
      unknown(withCommand),
      List(
        ContractCode.QueryInTriggers -> "domains[2].cases[0].triggers",
        ContractCode.CommandInUses -> "domains[2].cases[0].uses"
      )
    )
  }

  test("a live query resolves on a page's uses and is misfiled on its triggers") {
    val openInvoices =
      UseCase.LiveQuery("open-invoices", "Open invoices", "OpenInvoicesQuery", ValueShape.Integer())
    val used = withCases(page.copy(uses = List("open-invoices")), openInvoices)
    assertEquals(
      ContractReferences.resolve(used).map(_.usedQueries(page.copy(uses = List("open-invoices")))),
      Right(List(openInvoices))
    )

    val triggered = withCases(page.copy(triggers = List("open-invoices")), openInvoices)
    val issues = ContractReferences.resolve(triggered).left.map(_.toList).left.getOrElse(Nil)
    assertEquals(
      issues.map(issue => (issue.code, issue.path, issue.message)),
      List(
        (
          ContractCode.QueryInTriggers,
          "domains[0].cases[0].triggers",
          "'open-invoices' is a live-query — a page consumes live queries through 'uses', " +
            "'triggers' is for commands"
        )
      )
    )
  }

  test("a reference field accepts a system entity and hints the declared ids otherwise") {
    val field = Field("ownerId", "Owner", ValueShape.Reference("user"))
    val ghost = Field("ghostId", "Ghost", ValueShape.Reference("ghost"))
    val appointment = valid.model.entities.head
    val document = valid.copy(model =
      valid.model.copy(entities =
        appointment.copy(fields = appointment.fields ++ List(field, ghost)) ::
          valid.model.entities.tail
      )
    )
    ContractReferences.resolve(document) match
      case Left(issues) =>
        assertEquals(issues.map(_.path).toList, List("model.entities[0].fields[2].type.entity"))
        assert(
          issues.head.hint.exists(_.contains("declared entity ids: appointment, invoice")),
          issues
        )
        assert(
          issues.head.hint.exists(_.contains("'user' references the logged-in account")),
          issues
        )
      case Right(_) => fail("expected the ghost reference to dangle")
  }

  test("a scoped reference waits for its scope: an unknown entity hides its fields and states") {
    val command = UseCase.Command(
      "touch-ghost",
      "Touch ghost",
      "TouchGhostCommand",
      effects = NonEmptyList.of(Effect.Update("ghost", List("missing"), Some("gone")))
    )
    assertEquals(
      unknown(withCases(command)),
      List(ContractCode.UnknownEntityRef -> "domains[0].cases[0].effects[0].entity")
    )
  }

  test("a scoped reference inside a resolved scope reports its own code") {
    val command = UseCase.Command(
      "touch-invoice",
      "Touch invoice",
      "TouchInvoiceCommand",
      effects = NonEmptyList.of(
        Effect.Update("invoice", List("missing"), Some("gone")),
        Effect.Transition("invoice", "cancel")
      )
    )
    assertEquals(
      unknown(withCases(command)),
      List(
        ContractCode.UnknownFieldRef -> "domains[0].cases[0].effects[0].fields",
        ContractCode.UnknownStateRef -> "domains[0].cases[0].effects[0].state",
        ContractCode.UnknownTransitionRef -> "domains[0].cases[0].effects[1].transition"
      )
    )
  }

  test("an unknown lifecycle enum hides the lifecycle's states") {
    val appointment = valid.model.entities.head
    val lifecycle = appointment.lifecycle.map(_.copy(`enum` = "no-enum", initial = "nowhere"))
    val document = valid.copy(model =
      valid.model.copy(entities =
        appointment.copy(lifecycle = lifecycle) :: valid.model.entities.tail
      )
    )
    assertEquals(
      unknown(document),
      List(ContractCode.UnknownEnumRef -> "model.entities[0].lifecycle.enum")
    )
  }

  test("a dangling reference stops the semantic rules") {
    val issues = ContractFixtures.issuesOf(ContractFixtures.blankEntityTitled(dangling))
    assertEquals(issues.map(_.code), List(ContractCode.UnknownEntityRef), issues)
  }

  private val appointment = valid.model.entities.head
  private val invoice = valid.model.entities(1)
  private val appointmentLifecycle =
    appointment.lifecycle.getOrElse(throw AssertionError("appointment has a lifecycle"))
  private val cancel = appointmentLifecycle.transitions.head

  private def withAppointment(change: Entity => Entity): ContractDocument =
    valid.copy(model = valid.model.copy(entities = change(appointment) :: List(invoice)))

  private def withLifecycle(change: Lifecycle => Lifecycle): ContractDocument =
    withAppointment(_.copy(lifecycle = Some(change(appointmentLifecycle))))

  private def withCancel(change: Transition => Transition): ContractDocument =
    withLifecycle(lifecycle =>
      lifecycle.copy(transitions = change(cancel) :: lifecycle.transitions.tail)
    )

  private def withEnforcement(enforcement: Enforcement): ContractDocument =
    val rule = Rule("extra-rule", "Extra", None, Nil, RuleSeverity.Blocking, enforcement)
    valid.copy(domains = List(Domain("extra", None, None, Nil, List(rule), Nil)))

  private val reminder = ContractTemporalRule(
    "remind",
    "Remind",
    "Reminds before the visit.",
    NonEmptyList.of("client-cancel"),
    "appointment",
    "remind",
    TemporalAnchor("status"),
    AlreadyPast.Skip,
    action = TemporalAction.Emit(NonEmptyList.of(TemporalEmission("Reminded")))
  )

  private def withReminder(change: ContractTemporalRule => ContractTemporalRule): ContractDocument =
    valid.copy(temporalRules = List(change(reminder)))

  private def command(change: UseCase.Command => UseCase.Command): ContractDocument =
    withCases(
      change(
        UseCase.Command(
          "extra",
          "Extra",
          "ExtraCommand",
          effects = NonEmptyList.one(Effect.EmitEvent("Happened"))
        )
      )
    )

  private def query(result: ValueShape): ContractDocument =
    withCases(
      UseCase.ExternalQuery("find", "Find", "FindQuery", result = result)
    )

  private def liveQuery(change: UseCase.LiveQuery => UseCase.LiveQuery): ContractDocument =
    withCases(change(UseCase.LiveQuery("count", "Count", "CountQuery", ValueShape.Integer())))

  private def capturingReference(capture: CapturedField, targetEntity: String): Field =
    Field(
      "appointmentId",
      "Appointment",
      ValueShape.Reference(targetEntity),
      referenceSemantics = Some(ReferenceSemantics.Capture(NonEmptyList.of(capture)))
    )

  private def captured(
      capture: CapturedField,
      targetEntity: String = "appointment"
  ): ContractDocument =
    val owner = invoice.copy(fields = invoice.fields :+ capturingReference(capture, targetEntity))
    valid.copy(model = valid.model.copy(entities = List(appointment, owner)))

  private val entityPath = "model.entities[0]"
  private val cancelPath = s"$entityPath.lifecycle.transitions[0]"
  private val capturePath = "model.entities[1].fields[1].referenceSemantics.capturedFields[0]"

  private def withAccessPolicy(policy: AccessPolicyDeclaration): ContractDocument =
    valid.copy(accessPolicy = Some(policy))

  private def withAuthority(authority: PeopleAuthorityDeclaration): ContractDocument =
    withAccessPolicy(inviteOnlyPolicy.copy(authorities = List(authority)))

  private val adminInvites =
    PeopleAuthorityDeclaration("admin", canInvite = true, List("admin"), ManagementReach.Everyone)

  private val everySite: List[(String, ContractDocument, ContractCode, String)] = List(
    (
      "an entry's initial role",
      withAccessPolicy(
        inviteOnlyPolicy.copy(entry = EntryPolicyDeclaration.OpenSignUp(List("ghost")))
      ),
      ContractCode.UnknownRoleRef,
      "accessPolicy.entry.initialRoles"
    ),
    (
      "an entry's approver role",
      withAccessPolicy(
        inviteOnlyPolicy.copy(entry = EntryPolicyDeclaration.ApprovalRequired(Nil, List("ghost")))
      ),
      ContractCode.UnknownRoleRef,
      "accessPolicy.entry.approvers"
    ),
    (
      "a people authority's role",
      withAuthority(adminInvites.copy(role = "ghost")),
      ContractCode.UnknownRoleRef,
      "accessPolicy.authorities[0].role"
    ),
    (
      "a people authority's assignable role",
      withAuthority(adminInvites.copy(assignableRoles = List("ghost"))),
      ContractCode.UnknownRoleRef,
      "accessPolicy.authorities[0].assignableRoles"
    ),
    (
      "a builder role",
      withAccessPolicy(inviteOnlyPolicy.copy(builderRoles = List("ghost"))),
      ContractCode.UnknownRoleRef,
      "accessPolicy.builderRoles"
    ),
    (
      "an entity field's reference",
      withAppointment(entity =>
        entity.copy(fields = entity.fields :+ Field("g", "G", ValueShape.Reference("ghost")))
      ),
      ContractCode.UnknownEntityRef,
      s"$entityPath.fields[1].type.entity"
    ),
    (
      "an entity field's enum",
      withAppointment(entity =>
        entity.copy(fields = entity.fields :+ Field("g", "G", ValueShape.EnumRef("no-enum")))
      ),
      ContractCode.UnknownEnumRef,
      s"$entityPath.fields[1].type.enum"
    ),
    (
      "a command argument's reference",
      command(_.copy(args = List(Field("g", "G", ValueShape.Reference("ghost"))))),
      ContractCode.UnknownEntityRef,
      "domains[0].cases[0].args[0].type.entity"
    ),
    (
      "a patch argument's entity",
      command(
        _.copy(args =
          List(PatchArgument("g", "G", PatchOf("ghost", "G", NonEmptyList.one("status"))))
        )
      ),
      ContractCode.UnknownEntityRef,
      "domains[0].cases[0].args[0].type.entity"
    ),
    (
      "a patch argument's field",
      command(
        _.copy(args =
          List(PatchArgument("g", "G", PatchOf("appointment", "G", NonEmptyList.one("ghost"))))
        )
      ),
      ContractCode.UnknownFieldRef,
      "domains[0].cases[0].args[0].type.fields[0]"
    ),
    (
      "a query result's nested reference",
      query(
        ValueShape.ListOf(
          ValueShape.ObjectOf(List(Field("g", "G", ValueShape.Reference("ghost"))))
        )
      ),
      ContractCode.UnknownEntityRef,
      "domains[0].cases[0].result.items.fields[0].type.entity"
    ),
    (
      "a query result's enum",
      query(ValueShape.EnumRef("no-enum")),
      ContractCode.UnknownEnumRef,
      "domains[0].cases[0].result.enum"
    ),
    (
      "a live query argument's reference",
      liveQuery(_.copy(args = List(Field("g", "G", ValueShape.Reference("ghost"))))),
      ContractCode.UnknownEntityRef,
      "domains[0].cases[0].args[0].type.entity"
    ),
    (
      "a live query result's enum",
      liveQuery(_.copy(result = ValueShape.EnumRef("no-enum"))),
      ContractCode.UnknownEnumRef,
      "domains[0].cases[0].result.enum"
    ),
    (
      "a live query's owner argument",
      liveQuery(_.copy(access = Access.Owner("missing", "appointment"))),
      ContractCode.UnknownOwnerArgument,
      "domains[0].cases[0].access.argument"
    ),
    (
      "a use case's custom access rule",
      command(_.copy(access = Access.Custom("no-rule"))),
      ContractCode.UnknownRuleRef,
      "domains[0].cases[0].access.rule"
    ),
    (
      "a use case's owner entity",
      command(
        _.copy(
          args = List(Field("g", "G", ValueShape.Bool)),
          access = Access.Owner("g", "ghost")
        )
      ),
      ContractCode.UnknownEntityRef,
      "domains[0].cases[0].access.entity"
    ),
    (
      "a use case's owner argument",
      command(_.copy(access = Access.Owner("missing", "appointment"))),
      ContractCode.UnknownOwnerArgument,
      "domains[0].cases[0].access.argument"
    ),
    (
      "a unique key's field",
      withAppointment(_.copy(unique = List(UniqueConstraint(NonEmptyList.of("missing"))))),
      ContractCode.UnknownFieldRef,
      s"$entityPath.unique[0].fields"
    ),
    (
      "an ownership's owner field",
      withAppointment(_.copy(ownership = Some(Ownership("missing")))),
      ContractCode.UnknownOwnerField,
      s"$entityPath.ownership.ownerField"
    ),
    (
      "a custom visibility's rule",
      withAppointment(_.copy(visibility = Visibility.Custom("no-rule"))),
      ContractCode.UnknownRuleRef,
      s"$entityPath.visibility.rule"
    ),
    (
      "a lifecycle's state field",
      withLifecycle(_.copy(field = "missing")),
      ContractCode.UnknownLifecycleField,
      s"$entityPath.lifecycle.field"
    ),
    (
      "a lifecycle's initial state",
      withLifecycle(_.copy(initial = "nowhere")),
      ContractCode.UnknownStateRef,
      s"$entityPath.lifecycle.initial"
    ),
    (
      "a lifecycle's deletable state",
      withLifecycle(_.copy(deletableFrom = Some(NonEmptyList.of("nowhere")))),
      ContractCode.UnknownStateRef,
      s"$entityPath.lifecycle.deletableFrom"
    ),
    (
      "a transition's source state",
      withCancel(_.copy(from = NonEmptyList.of("nowhere"))),
      ContractCode.UnknownStateRef,
      s"$cancelPath.from"
    ),
    (
      "a transition's target state",
      withCancel(_.copy(to = "nowhere")),
      ContractCode.UnknownStateRef,
      s"$cancelPath.to"
    ),
    (
      "a transition fact's entity",
      withCancel(_.copy(facts = List(TransitionFact("ghost", "subjectId")))),
      ContractCode.UnknownEntityRef,
      s"$cancelPath.facts[0].entity"
    ),
    (
      "a transition's rule",
      withCancel(_.copy(rules = List("no-rule"))),
      ContractCode.UnknownRuleRef,
      s"$cancelPath.rules"
    ),
    (
      "a transition's scoped role",
      withCancel(_.copy(access = Access.Scoped(NonEmptyList.of("no-role")))),
      ContractCode.UnknownRoleRef,
      s"$cancelPath.access.roles"
    ),
    (
      "a transition's owner argument",
      withCancel(_.copy(access = Access.Owner("missing", "appointment"))),
      ContractCode.UnknownOwnerArgument,
      s"$cancelPath.access.argument"
    ),
    (
      "a captured field's source",
      captured(CapturedField("missing", "status")),
      ContractCode.UnknownCaptureSource,
      s"$capturePath.source"
    ),
    (
      "a captured field's target",
      captured(CapturedField("status", "missing")),
      ContractCode.UnknownCaptureTarget,
      s"$capturePath.target"
    ),
    (
      "a temporal rule's entity",
      withReminder(_.copy(entity = "ghost", anchor = TemporalAnchor("missing"))),
      ContractCode.UnknownEntityRef,
      "temporalRules[0].entity"
    ),
    (
      "a temporal rule's target use case",
      withReminder(_.copy(appliesTo = NonEmptyList.of("no-case"))),
      ContractCode.UnknownUseCaseRef,
      "temporalRules[0].appliesTo"
    ),
    (
      "a temporal rule's anchor field",
      withReminder(_.copy(anchor = TemporalAnchor("missing"))),
      ContractCode.UnknownTemporalAnchorField,
      "temporalRules[0].anchor.field"
    ),
    (
      "a temporal condition's field",
      withReminder(
        _.copy(conditions =
          List(TemporalCondition("missing", TemporalConditionOperator.Equals, "confirmed"))
        )
      ),
      ContractCode.UnknownTemporalConditionField,
      "temporalRules[0].conditions[0].field"
    ),
    (
      "a temporal condition's state",
      withReminder(
        _.copy(conditions =
          List(TemporalCondition("status", TemporalConditionOperator.Equals, "nowhere"))
        )
      ),
      ContractCode.UnknownStateRef,
      "temporalRules[0].conditions[0].state"
    ),
    (
      "a rule's target use case",
      valid.copy(domains =
        List(
          Domain(
            "extra",
            None,
            None,
            Nil,
            List(Rule("r", "R", None, List("no-case"), RuleSeverity.Warning, Enforcement.Advisory)),
            Nil
          )
        )
      ),
      ContractCode.UnknownUseCaseRef,
      "domains[0].rules[0].appliesTo"
    ),
    (
      "a write constraint's field",
      withEnforcement(
        Enforcement.WriteConstraint(
          "FROZEN",
          "appointment",
          NonEmptySet.of(ContractMutationVerb.Update),
          List("missing")
        )
      ),
      ContractCode.UnknownFieldRef,
      "domains[0].rules[0].enforcement.fields"
    ),
    (
      "a minimum-time window's entity",
      withEnforcement(
        Enforcement
          .MinTimeBefore("EARLY", "ghost", TemporalAnchor("missing"), TimeAmount(3, TimeUnit.Hours))
      ),
      ContractCode.UnknownEntityRef,
      "domains[0].rules[0].enforcement.entity"
    ),
    (
      "a minimum-time window's anchor field",
      withEnforcement(
        Enforcement.MinTimeBefore(
          "EARLY",
          "appointment",
          TemporalAnchor("missing"),
          TimeAmount(3, TimeUnit.Hours)
        )
      ),
      ContractCode.UnknownFieldRef,
      "domains[0].rules[0].enforcement.anchor.field"
    ),
    (
      "an invariant's entity",
      withEnforcement(Enforcement.Invariant("NO_OVERLAP", List("ghost"))),
      ContractCode.UnknownEntityRef,
      "domains[0].rules[0].enforcement.entities"
    ),
    (
      "a workflow's transition",
      withEnforcement(Enforcement.Workflow("no-transition", "LATE")),
      ContractCode.UnknownTransitionRef,
      "domains[0].rules[0].enforcement.transition"
    ),
    (
      "an access rule's rule",
      withEnforcement(Enforcement.AccessRule("no-rule", "DENIED")),
      ContractCode.UnknownRuleRef,
      "domains[0].rules[0].enforcement.rule"
    ),
    (
      "a diagram's ref",
      valid.copy(domains =
        List(
          Domain(
            "extra",
            None,
            None,
            Nil,
            Nil,
            List(Diagram("flow", DiagramType.Flow, "Flow", None, List("ghost"), "graph TD"))
          )
        )
      ),
      ContractCode.UnknownDiagramRef,
      "domains[0].diagrams[0].refs"
    )
  )

  everySite.foreach { (site, document, code, path) =>
    test(s"$site reports ${code.toString} at its path") {
      assertEquals(unknown(document), List(code -> path))
    }
  }

  test("a scoped name's message names its scope") {
    val messages = ContractReferences.resolve(withLifecycle(_.copy(initial = "nowhere"))) match
      case Left(issues) => issues.toList.map(_.message)
      case Right(_) => Nil
    assertEquals(messages, List("unknown state 'nowhere' for enum 'appointment-status'"))
  }

  test("an unknown temporal rule entity hides its anchor field and conditions") {
    val document = withReminder(
      _.copy(
        entity = "ghost",
        anchor = TemporalAnchor("missing"),
        conditions = List(TemporalCondition("missing", TemporalConditionOperator.Equals, "nowhere"))
      )
    )
    assertEquals(
      unknown(document),
      List(ContractCode.UnknownEntityRef -> "temporalRules[0].entity")
    )
  }

  test("a condition on a field declared twice leaves its state to DUPLICATE_FIELD") {
    val secondStatus = Field("status", "Status", ValueShape.EnumRef("invoice-status"))
    val document = withAppointment(entity => entity.copy(fields = entity.fields :+ secondStatus))
      .copy(temporalRules =
        List(
          reminder.copy(
            appliesTo = NonEmptyList.of(clientCancel.id),
            conditions =
              List(TemporalCondition("status", TemporalConditionOperator.Equals, "settled"))
          )
        )
      )
    assertEquals(unknown(document), Nil)
    val issues = ContractFixtures.issuesOf(document)
    assert(issues.exists(_.code == ContractCode.DuplicateField), issues)
  }

  test("an unknown reference target hides its captured fields") {
    val semantics = ReferenceSemantics.Capture(NonEmptyList.of(CapturedField("missing", "missing")))
    val ghost =
      Field("ghostId", "Ghost", ValueShape.Reference("ghost"), referenceSemantics = Some(semantics))
    val document = valid.copy(model =
      valid.model.copy(entities = List(appointment, invoice.copy(fields = invoice.fields :+ ghost)))
    )
    assertEquals(
      unknown(document),
      List(ContractCode.UnknownEntityRef -> "model.entities[1].fields[1].type.entity")
    )
  }

  test("a capture the semantic rules forbid is left for them to report") {
    val danglingCapture = CapturedField("missing", "missing")
    val receipt = Entity(
      "receipt",
      "Receipt",
      "Receipt",
      "What an appointment cost.",
      List(capturingReference(danglingCapture, "appointment")),
      visibility = Visibility.Authenticated
    )
    val currentStateCapture =
      valid.copy(model = valid.model.copy(entities = valid.model.entities :+ receipt))
    val systemCapture = captured(danglingCapture, targetEntity = SystemEntity.User.id)
    assertEquals(unknown(currentStateCapture), Nil)
    assertEquals(unknown(systemCapture), Nil)
    val currentStateIssues = issuesOf(currentStateCapture)
    assert(
      currentStateIssues.exists(_.code == ContractCode.CurrentStateCaptureForbidden),
      currentStateIssues
    )
    val systemIssues = issuesOf(systemCapture)
    assert(
      systemIssues.exists(_.code == ContractCode.SystemReferenceCaptureForbidden),
      systemIssues
    )
  }

  test("an unknown write-constraint entity hides its fields") {
    val document =
      withEnforcement(
        Enforcement.WriteConstraint(
          "FROZEN",
          "ghost",
          NonEmptySet.of(ContractMutationVerb.Update),
          List("missing")
        )
      )
    assertEquals(
      unknown(document),
      List(ContractCode.UnknownEntityRef -> "domains[0].rules[0].enforcement.entity")
    )
  }

  test("a duplicate entity id is reported and its fields are not checked against either copy") {
    val notes = Field("notes", "Notes", ValueShape.Text())
    val secondCopy = appointment.copy(fields = appointment.fields :+ notes)
    val update = UseCase.Command(
      "annotate",
      "Annotate",
      "AnnotateCommand",
      effects = NonEmptyList.of(Effect.Update("appointment", List("notes")))
    )
    val document = withCases(update).copy(model =
      valid.model.copy(entities = valid.model.entities :+ secondCopy)
    )
    assertEquals(unknown(document), List(ContractCode.DuplicateEntityId -> "model.entities[2].id"))
  }

  test("a workflow naming a duplicated entity's transition reports only the duplicate") {
    val document = withEnforcement(Enforcement.Workflow(cancel.id, "LATE"))
      .copy(model = valid.model.copy(entities = valid.model.entities :+ appointment))
    assertEquals(unknown(document), List(ContractCode.DuplicateEntityId -> "model.entities[2].id"))
  }

  test("a state written to an entity without a lifecycle says it declares none") {
    val note = Entity("note", "Note", "Note", "A note.", visibility = Visibility.Authenticated)
    val document =
      command(_.copy(effects = NonEmptyList.of(Effect.Create("note", Some("open"))))).copy(
        model = valid.model.copy(entities = valid.model.entities :+ note)
      )
    val messages = ContractReferences.resolve(document) match
      case Left(issues) => issues.toList.map(_.message)
      case Right(_) => Nil
    assertEquals(
      messages,
      List("unknown state 'open' for entity 'note', which declares no lifecycle")
    )
  }

  test("a duplicate use case id is reported, not misfiled as the first copy's kind") {
    val first = UseCase.ExternalQuery("dup", "Dup", "DupQuery", result = ValueShape.Bool)
    val second = UseCase.Command(
      "dup",
      "Dup",
      "DupCommand",
      effects = NonEmptyList.one(Effect.EmitEvent("Happened"))
    )
    assertEquals(
      unknown(withCases(page.copy(triggers = List("dup")), first, second)),
      List(ContractCode.DuplicateUseCaseId -> "domains[0].cases[2].id")
    )
  }

  test("a duplicate use case ref is reported at the subcase's own path") {
    val parent = UseCase.Command(
      "parent",
      "Parent",
      "SharedCommand",
      effects = NonEmptyList.one(Effect.EmitEvent("Happened"))
    )
    val child = UseCase.Command(
      "child",
      "Child",
      "SharedCommand",
      effects = NonEmptyList.one(Effect.EmitEvent("Happened"))
    )
    val issues = ContractFixtures.issuesOf(withCases(parent.copy(subcases = List(child))))
    assertEquals(
      issues.filter(_.code == ContractCode.DuplicateUseCaseRef).map(_.path),
      List("domains[0].cases[0].subcases[0].ref")
    )
  }

  test("each kind the resolver indexes by id reports its duplicates") {
    val role = valid.model.roles.head
    val enumeration = valid.model.enums.head
    val rule = Rule("r", "R", None, Nil, RuleSeverity.Warning, Enforcement.Advisory)
    val invoiceWithCancel = invoice.copy(lifecycle =
      invoice.lifecycle.map(lifecycle =>
        lifecycle.copy(transitions =
          lifecycle.transitions :+ cancel.copy(from = NonEmptyList.of("open"))
        )
      )
    )
    val document = valid.copy(
      model = valid.model.copy(
        entities = List(appointment, invoiceWithCancel),
        enums = valid.model.enums :+ enumeration.copy(
          id = "extra-status",
          values = enumeration.values :+ enumeration.values.head
        ),
        roles = List(role, role)
      ),
      domains = valid.domains :+ Domain("extra", None, None, Nil, List(rule, rule), Nil)
    )
    assertEquals(
      unknown(document),
      List(
        ContractCode.DuplicateEnumValueId -> "model.enums[2].values[3].id",
        ContractCode.DuplicateRoleId -> "model.roles[1].id",
        ContractCode.DuplicateTransitionId -> "model.entities[1].lifecycle.transitions[2].id",
        ContractCode.DuplicateRuleId -> "domains[2].rules[1].id"
      )
    )
  }

  test("a duplicate enum id is reported by the resolver") {
    val document =
      valid.copy(model = valid.model.copy(enums = valid.model.enums :+ valid.model.enums.head))
    assertEquals(unknown(document), List(ContractCode.DuplicateEnumId -> "model.enums[2].id"))
  }

  test("a nested subcase resolves, never as a dangling name") {
    val grandchild = UseCase.Command(
      "grandchild",
      "Grandchild",
      "GrandchildCommand",
      effects = NonEmptyList.one(Effect.EmitEvent("Happened"))
    )
    val child = UseCase.Command(
      "child",
      "Child",
      "ChildCommand",
      subcases = List(grandchild),
      effects = NonEmptyList.one(Effect.EmitEvent("Happened"))
    )
    val parent =
      UseCase.Command(
        "parent",
        "Parent",
        "ParentCommand",
        subcases = List(child),
        effects = NonEmptyList.one(Effect.EmitEvent("Happened"))
      )
    val document = withCases(parent, page.copy(triggers = List("grandchild")))
    assertEquals(unknown(document), Nil)
  }

  private val reviewer = Role("reviewer", "Reviewer", "quality:review", "Reviews bookings.")
  private val reviewerAccess = Access.Scoped(NonEmptyList.of("reviewer", "admin"))
  private val seeOwn =
    Rule("see-own", "See own", None, List("home"), RuleSeverity.Blocking, Enforcement.Advisory)
  private val gates = Rule(
    "gates",
    "Gates",
    None,
    Nil,
    RuleSeverity.Blocking,
    NonEmptyList.of(
      Enforcement.WriteConstraint(
        "FROZEN",
        "appointment",
        NonEmptySet.of(ContractMutationVerb.Update),
        List("status")
      ),
      Enforcement.MinTimeBefore(
        "EARLY",
        "appointment",
        TemporalAnchor("status"),
        TimeAmount(3, TimeUnit.Hours)
      ),
      Enforcement.Workflow("cancel", "LATE")
    )
  )
  private val listInvoices = UseCase.ExternalQuery(
    "list-invoices",
    "List invoices",
    "ListInvoicesQuery",
    args = List(Field("ownerId", "Owner", ValueShape.Reference("user"))),
    access = Access.Owner("ownerId", "invoice"),
    result = ValueShape.ListOf(
      ValueShape.ObjectOf(List(Field("invoiceId", "Invoice", ValueShape.Reference("invoice"))))
    )
  )
  private val openInvoiceStatuses = UseCase.LiveQuery(
    "open-invoice-statuses",
    "Open invoice statuses",
    "OpenInvoiceStatusesQuery",
    args = List(Field("ownerId", "Owner", ValueShape.Reference("user"))),
    access = Access.Owner("ownerId", "invoice"),
    rules = List("cancel-window"),
    result = ValueShape.ListOf(ValueShape.EnumRef("appointment-status"))
  )
  private val board = page.copy(
    shows = List("appointment"),
    triggers = List("open-invoice"),
    uses = List("list-invoices", "open-invoice-statuses"),
    rules = List("cancel-window"),
    access = reviewerAccess
  )
  private val rewrite = UseCase.Command(
    "rewrite",
    "Rewrite",
    "RewriteCommand",
    args = List(
      PatchArgument(
        "appointment",
        "Appointment",
        PatchOf("appointment", "Rewrite", NonEmptyList.one("status"))
      )
    ),
    effects = NonEmptyList.of(
      Effect.Create("invoice", Some("open")),
      Effect.Update("appointment", List("status"), Some("cancelled")),
      Effect.Delete("invoice"),
      Effect.Transition("appointment", "cancel")
    )
  )
  private val reviewedCancel = cancel.copy(
    rules = List("cancel-window"),
    access = reviewerAccess,
    facts = List(TransitionFact("invoice", "invoiceId"))
  )

  private val accountOwner = Field("ownerId", "Owner", ValueShape.Reference("user"))
  private val appointmentStatusCopy =
    capturingReference(CapturedField("status", "status"), "appointment")
  private val confirmedOnly =
    TemporalCondition("status", TemporalConditionOperator.Equals, "confirmed")

  /** A node of every type a lookup takes, at every position the walk visits. */
  private val everyLookupNode: ContractDocument =
    val entities = List(
      appointment.copy(
        fields = appointment.fields :+ accountOwner,
        ownership = Some(Ownership(accountOwner.name)),
        visibility = Visibility.Custom("see-own"),
        lifecycle = Some(
          appointmentLifecycle.copy(transitions =
            reviewedCancel :: appointmentLifecycle.transitions.tail
          )
        )
      ),
      invoice.copy(fields = invoice.fields :+ appointmentStatusCopy)
    )
    valid.copy(
      model = valid.model.copy(entities = entities, roles = valid.model.roles :+ reviewer),
      accessPolicy = Some(
        AccessPolicyDeclaration(
          EntryPolicyDeclaration.ApprovalRequired(List("reviewer"), List("admin")),
          List(adminInvites.copy(assignableRoles = List("reviewer"))),
          builderRoles = List("admin")
        )
      ),
      temporalRules = List(
        reminder
          .copy(appliesTo = NonEmptyList.of("client-cancel"), conditions = List(confirmedOnly))
      ),
      domains = valid.domains :+ Domain(
        "review",
        None,
        None,
        List(board, listInvoices, openInvoiceStatuses, rewrite),
        List(seeOwn, gates),
        Nil
      )
    )

  private val ghost = "ghost"

  /** `dangle` copies a node once per name the lookup reads, that name unknown. */
  private final case class Lookup(
      name: String,
      call: PartialFunction[Any, Any],
      dangle: PartialFunction[Any, List[Any]]
  )

  private def eachDangled(names: List[String]): List[List[String]] =
    names.indices.toList.map(names.updated(_, ghost))

  private def eachDangled(names: NonEmptyList[String]): List[NonEmptyList[String]] =
    eachDangled(names.toList).map(NonEmptyList.fromListUnsafe)

  private def danglingLifecycles(lifecycle: Lifecycle): List[Lifecycle] =
    val transitions = lifecycle.transitions.zipWithIndex.flatMap((transition, index) =>
      (eachDangled(transition.from).map(from => transition.copy(from = from)) :+
        transition.copy(to = ghost))
        .map(dangled => lifecycle.copy(transitions = lifecycle.transitions.updated(index, dangled)))
    )
    lifecycle.copy(`enum` = ghost) :: lifecycle.copy(initial = ghost) :: transitions

  private def lookups(references: ContractReferences): List[Lookup] = List(
    Lookup(
      "entity",
      { case node: ContractReferences.EntityNamingNode => references.entity(node) },
      {
        case rule: ContractTemporalRule => List(rule.copy(entity = ghost))
        case fact: TransitionFact => List(fact.copy(entity = ghost))
        case effect: Effect.Create => List(effect.copy(entity = ghost))
        case effect: Effect.Update => List(effect.copy(entity = ghost))
        case effect: Effect.Delete => List(effect.copy(entity = ghost))
        case effect: Effect.Transition => List(effect.copy(entity = ghost))
        case constraint: Enforcement.WriteConstraint => List(constraint.copy(entity = ghost))
        case window: Enforcement.MinTimeBefore => List(window.copy(entity = ghost))
        case patch: PatchOf => List(patch.copy(entity = ghost))
      }
    ),
    Lookup(
      "target",
      { case shape: ValueShape.Reference =>
        (references.target(shape), references.targetRef(shape))
      },
      { case _: ValueShape.Reference => List(ValueShape.Reference(ghost)) }
    ),
    Lookup(
      "enumShape",
      { case shape: ValueShape.EnumRef => references.enumeration(shape) },
      { case _: ValueShape.EnumRef => List(ValueShape.EnumRef(ghost)) }
    ),
    Lookup(
      "lifecycle",
      { case lifecycle: Lifecycle =>
        (
          references.enumeration(lifecycle),
          references.initialState(lifecycle),
          references.edges(lifecycle)
        )
      },
      { case lifecycle: Lifecycle => danglingLifecycles(lifecycle) }
    ),
    Lookup(
      "rule",
      { case visibility: Visibility.Custom => references.rule(visibility) },
      { case _: Visibility.Custom => List(Visibility.Custom(ghost)) }
    ),
    Lookup(
      "useCaseRules",
      { case useCase: UseCase =>
        (
          references.ownRules(useCase),
          references.attachedRules(useCase),
          references.attachedTemporalRules(useCase)
        )
      },
      {
        case command: UseCase.Command =>
          eachDangled(command.rules).map(rules => command.copy(rules = rules))
        case query: UseCase.ExternalQuery =>
          eachDangled(query.rules).map(rules => query.copy(rules = rules))
        case query: UseCase.LiveQuery =>
          eachDangled(query.rules).map(rules => query.copy(rules = rules))
        case page: UseCase.Navigation =>
          eachDangled(page.rules).map(rules => page.copy(rules = rules))
      }
    ),
    Lookup(
      "page",
      { case page: UseCase.Navigation =>
        (
          references.shownEntities(page),
          references.triggeredCommands(page),
          references.usedQueries(page)
        )
      },
      { case page: UseCase.Navigation =>
        eachDangled(page.shows).map(shows => page.copy(shows = shows)) ++
          eachDangled(page.triggers).map(triggers => page.copy(triggers = triggers)) ++
          eachDangled(page.uses).map(uses => page.copy(uses = uses))
      }
    ),
    Lookup(
      "transitionRules",
      { case transition: Transition =>
        (references.ownRules(transition), references.attachedRules(transition))
      },
      { case transition: Transition =>
        eachDangled(transition.rules).map(rules => transition.copy(rules = rules))
      }
    ),
    Lookup(
      "governedUseCases",
      { case node: (Rule | ContractTemporalRule) => references.governedUseCases(node) },
      {
        case rule: Rule => eachDangled(rule.appliesTo).map(names => rule.copy(appliesTo = names))
        case rule: ContractTemporalRule =>
          eachDangled(rule.appliesTo).map(names => rule.copy(appliesTo = names))
      }
    ),
    Lookup(
      "transition",
      { case effect: Effect.Transition => references.transition(effect) },
      { case effect: Effect.Transition =>
        List(effect.copy(entity = ghost), effect.copy(transition = ghost))
      }
    ),
    Lookup(
      "scopes",
      { case access: Access.Scoped => references.scopes(access) },
      { case access: Access.Scoped =>
        eachDangled(access.roles).map(roles => access.copy(roles = roles))
      }
    ),
    Lookup(
      "declaredAccess",
      { case policy: AccessPolicyDeclaration => references.declaredAccess(policy) },
      { case policy: AccessPolicyDeclaration => danglingPolicies(policy) }
    ),
    Lookup(
      "ownerField",
      { case entity: Entity => references.ownerField(entity) },
      { case entity: Entity =>
        entity.ownership.toList.map(_ => entity.copy(ownership = Some(Ownership(ghost))))
      }
    ),
    Lookup(
      "stateField",
      { case entity: Entity => entity.lifecycle.map(references.stateField(entity, _)) },
      { case entity: Entity =>
        entity.lifecycle.toList.map(lifecycle =>
          entity.copy(lifecycle = Some(lifecycle.copy(field = ghost)))
        )
      }
    ),
    Lookup(
      "captures",
      { case entity: Entity => entity.fields.map(references.captures(entity, _)) },
      { case entity: Entity => danglingCaptures(entity) }
    ),
    Lookup(
      "anchorField",
      { case node: (ContractTemporalRule | Enforcement.MinTimeBefore) =>
        references.anchorField(node)
      },
      {
        case rule: ContractTemporalRule => List(rule.copy(anchor = TemporalAnchor(ghost)))
        case window: Enforcement.MinTimeBefore => List(window.copy(anchor = TemporalAnchor(ghost)))
      }
    ),
    Lookup(
      "conditionFields",
      { case rule: ContractTemporalRule => references.conditionFields(rule) },
      { case rule: ContractTemporalRule =>
        rule.conditions.indices.toList.map(index =>
          rule.copy(conditions =
            rule.conditions.updated(index, rule.conditions(index).copy(field = ghost))
          )
        )
      }
    ),
    Lookup(
      "ownerArgument",
      { case operation: UseCase.Operation => references.ownerArgument(operation) },
      {
        case command: UseCase.Command =>
          danglingOwner(command.access).map(access => command.copy(access = access))
        case query: UseCase.ExternalQuery =>
          danglingOwner(query.access).map(access => query.copy(access = access))
        case query: UseCase.LiveQuery =>
          danglingOwner(query.access).map(access => query.copy(access = access))
      }
    )
  )

  private def danglingPolicies(policy: AccessPolicyDeclaration): List[AccessPolicyDeclaration] =
    val entries = policy.entry match
      case EntryPolicyDeclaration.InviteOnly => Nil
      case EntryPolicyDeclaration.OpenSignUp(initialRoles) =>
        eachDangled(initialRoles).map(EntryPolicyDeclaration.OpenSignUp(_))
      case EntryPolicyDeclaration.ApprovalRequired(initialRoles, approvers) =>
        eachDangled(initialRoles).map(EntryPolicyDeclaration.ApprovalRequired(_, approvers)) ++
          eachDangled(approvers).map(EntryPolicyDeclaration.ApprovalRequired(initialRoles, _))
    val authorities = policy.authorities.zipWithIndex.flatMap((authority, index) =>
      (authority.copy(role = ghost) ::
        eachDangled(authority.assignableRoles).map(roles =>
          authority.copy(assignableRoles = roles)
        ))
        .map(dangled => policy.authorities.updated(index, dangled))
    )
    entries.map(entry => policy.copy(entry = entry)) ++
      authorities.map(dangled => policy.copy(authorities = dangled)) ++
      eachDangled(policy.builderRoles).map(roles => policy.copy(builderRoles = roles))

  private def danglingOwner(access: Access): List[Access] = access match
    case owner: Access.Owner => List(owner.copy(argument = ghost))
    case _ => Nil

  private def danglingCaptures(entity: Entity): List[Entity] =
    for
      (field, fieldIndex) <- entity.fields.zipWithIndex
      case semantics: ReferenceSemantics.Capture <- field.referenceSemantics.toList
      (capture, captureIndex) <- semantics.capturedFields.toList.zipWithIndex
      dangled <- List(capture.copy(source = ghost), capture.copy(target = ghost))
    yield
      val capturedFields = NonEmptyList.fromListUnsafe(
        semantics.capturedFields.toList.updated(captureIndex, dangled)
      )
      val dangledField =
        field.copy(referenceSemantics = Some(semantics.copy(capturedFields = capturedFields)))
      entity.copy(fields = entity.fields.updated(fieldIndex, dangledField))

  /** Each node with its position: the child indexes that lead to it. */
  private def positioned(value: Any, position: List[Int] = Nil): List[(List[Int], Any)] =
    def children(nodes: List[Any]): List[(List[Int], Any)] =
      nodes.zipWithIndex.flatMap((child, index) => positioned(child, position :+ index))
    value match
      case iterable: Iterable[?] => children(iterable.toList)
      case product: Product => (position -> product) :: children(product.productIterator.toList)
      case _ => Nil

  private def replacedAt(value: Any, position: List[Int], replacement: Any): Any =
    position match
      case Nil => replacement
      case index :: rest =>
        value match
          case list: List[?] => list.updated(index, replacedAt(list(index), rest, replacement))
          case product: Product =>
            val fields = product.productIterator.toList
            rebuilt(product, fields.updated(index, replacedAt(fields(index), rest, replacement)))
          case other => fail(s"cannot descend into $other")

  private def rebuilt(product: Product, fields: List[Any]): Any =
    product.getClass.getConstructors
      .find(_.getParameterCount == product.productArity)
      .getOrElse(fail(s"no public field constructor for ${product.getClass}"))
      .newInstance(fields.map(_.asInstanceOf[AnyRef])*)

  private lazy val everyLookupNodeReferences: ContractReferences = ContractReferences
    .resolve(everyLookupNode)
    .fold(issues => fail(s"fixture does not resolve: ${issues.toList}"), identity)

  test("every lookup answers every node of its parameter type the document holds") {
    val references = everyLookupNodeReferences
    val answered = for
      (_, node) <- positioned(everyLookupNode)
      lookup <- lookups(references)
      if lookup.call.isDefinedAt(node)
    yield lookup.name -> lookup.call(node)
    assertEquals(answered.map(_._1).distinct.sorted, lookups(references).map(_.name).sorted)
  }

  test("each name dangling at any node a lookup takes stops resolution") {
    val dangled = for
      (position, node) <- positioned(everyLookupNode)
      lookup <- lookups(everyLookupNodeReferences)
      if lookup.dangle.isDefinedAt(node)
      variant <- lookup.dangle(node)
    yield (lookup.name, s"${lookup.name} at $position: $variant") ->
      replacedAt(everyLookupNode, position, variant).asInstanceOf[ContractDocument]
    assertEquals(
      dangled.map(_._1._1).distinct.sorted,
      lookups(everyLookupNodeReferences).map(_.name).sorted
    )
    val unreported = dangled.collect {
      case ((_, variant), document) if ContractReferences.resolve(document).isRight => variant
    }
    assertEquals(unreported, Nil)
  }

  test("declaredAccess names each role by the permission of its AppScope case") {
    val frontDesk = Role("front-desk", "Front desk", "front-desk", "Greets clients.")
    val policy = AccessPolicyDeclaration(
      EntryPolicyDeclaration.ApprovalRequired(List("front-desk"), List("admin")),
      List(
        PeopleAuthorityDeclaration(
          "admin",
          canInvite = true,
          List("front-desk"),
          ManagementReach.WithinAssignableRoles
        )
      ),
      builderRoles = List("admin", "front-desk")
    )
    val contract = loadedContract(
      valid.copy(
        model = valid.model.copy(roles = valid.model.roles :+ frontDesk),
        accessPolicy = Some(policy)
      )
    )
    val admin = PermissionScope("Admin")
    val frontDeskScope = PermissionScope("FrontDesk")
    val frontDeskRoles =
      AdmissionRoles.of(Set(frontDeskScope)).fold(reserved => fail(s"$reserved"), identity)
    assertEquals(
      contract.declaredAccess(policy),
      DeclaredAccess(
        AccessPolicy(
          EntryPolicy.ApprovalRequired(frontDeskRoles),
          ApprovalAuthority.DeclaredFor(NonEmptySet.one(admin)),
          List(
            PeopleAuthority(
              admin,
              PeopleGrants(
                canInvite = true,
                frontDeskRoles,
                ManagementReach.WithinAssignableRoles
              )
            )
          )
        ),
        builderRoles = Set(admin, frontDeskScope)
      )
    )
  }

  test("declaredAccess leaves approval undeclared for an approval entry without approvers") {
    val policy = inviteOnlyPolicy.copy(entry = EntryPolicyDeclaration.ApprovalRequired(Nil, Nil))
    val contract = loadedContract(valid.copy(accessPolicy = Some(policy)))
    assertEquals(
      contract.declaredAccess(policy).policy,
      AccessPolicy(
        EntryPolicy.ApprovalRequired(AdmissionRoles.none),
        ApprovalAuthority.Undeclared,
        Nil
      )
    )
  }

  test("declaredAccess maps invite-only and open sign-up entries") {
    def declared(entry: EntryPolicyDeclaration): EntryPolicy =
      val policy = inviteOnlyPolicy.copy(entry = entry)
      loadedContract(valid.copy(accessPolicy = Some(policy))).declaredAccess(policy).policy.entry
    val admin = AdmissionRoles.of(Set(PermissionScope("Admin"))).toOption.get
    assertEquals(declared(EntryPolicyDeclaration.InviteOnly), EntryPolicy.InviteOnly)
    assertEquals(
      declared(EntryPolicyDeclaration.OpenSignUp(List("admin"))),
      EntryPolicy.OpenSignUp(admin)
    )
  }

  test("a role's permission is its kebab-case scope as an AppScope case name") {
    assertEquals(Role("a", "A", "admin", "").permission, PermissionScope("Admin"))
    assertEquals(Role("m", "M", "manage-orders", "").permission, PermissionScope("ManageOrders"))
  }

  test("each lookup answers the declarations its node names") {
    // Many semantic rules reject this fixture; resolution does not.
    val contract = resolvedOnlyContract(everyLookupNode)
    val reviewedCancelInContract = contract.document.transitions.map(_._2).find(_.id == "cancel")
    assertEquals(contract.scopes(reviewerAccess), NonEmptyList.of("quality:review", "admin"))
    assertEquals(contract.rule(Visibility.Custom("see-own")).id, "see-own")
    assertEquals(contract.ownRules(board).map(_.id), List("cancel-window"))
    assertEquals(contract.attachedRules(board).map(_.id), List("cancel-window", "see-own"))
    assertEquals(contract.attachedRules(clientCancel).map(_.id), List("cancel-window"))
    assertEquals(contract.attachedTemporalRules(clientCancel).map(_.id), List("remind"))
    assertEquals(contract.attachedTemporalRules(board), Nil)
    assertEquals(
      reviewedCancelInContract.map(contract.ownRules(_).map(_.id)),
      Some(List("cancel-window"))
    )
    assertEquals(
      reviewedCancelInContract.map(contract.attachedRules(_).map(_.id)),
      Some(List("cancel-window", "gates"))
    )
    assertEquals(contract.governedUseCases(seeOwn).map(_.id), List("home"))
    assertEquals(contract.shownEntities(board).map(_.id), List("appointment"))
    assertEquals(contract.triggeredCommands(board).map(_.id), List("open-invoice"))
    assertEquals(
      contract.usedQueries(board).map(_.id),
      List("list-invoices", "open-invoice-statuses")
    )
  }

  test("an app entity declaring a system entity's id is the target, as in the walk") {
    val user = appointment.copy(id = "user", lifecycle = None, fields = Nil)
    val document = valid.copy(model = valid.model.copy(entities = valid.model.entities :+ user))
    // Semantic rules reject the id (RESERVED_ENTITY_ID); resolution does not.
    val appTarget = resolvedOnlyContract(document).target(ValueShape.Reference("user"))
    assertEquals(appTarget, ReferenceTarget.App(user))
    assertEquals((appTarget.id, appTarget.ref), ("user", user.ref))
    val capturing = captured(CapturedField("missing", "status"), targetEntity = "user")
    assertEquals(
      unknown(
        capturing.copy(model = capturing.model.copy(entities = capturing.model.entities :+ user))
      ),
      List(ContractCode.UnknownCaptureSource -> s"$capturePath.source")
    )
    val systemTarget = emptyContract.target(ValueShape.Reference("user"))
    assertEquals(systemTarget, ReferenceTarget.System(SystemEntity.User))
    assertEquals((systemTarget.id, systemTarget.ref), ("user", "User"))
  }

  test("a capture conflicts with a system target and with a current-state owner") {
    val currentState = invoice.copy(recordKind = RecordKind.CurrentState)
    val appTarget = ReferenceTarget.App(appointment)
    val systemTarget = ReferenceTarget.System(SystemEntity.User)
    assertEquals(CaptureConflict.of(invoice, appTarget), Nil)
    assertEquals(CaptureConflict.of(invoice, systemTarget), List(CaptureConflict.SystemTarget))
    assertEquals(
      CaptureConflict.of(currentState, systemTarget),
      List(CaptureConflict.SystemTarget, CaptureConflict.CurrentStateOwner)
    )
    assertEquals(
      CaptureConflict.of(currentState, appTarget),
      List(CaptureConflict.CurrentStateOwner)
    )
  }

  test("a name the resolver never checked is a programmer error naming it") {
    val error = intercept[IllegalStateException](
      loadedContract(valid).rule(Visibility.Custom("never-declared"))
    )
    assert(error.getMessage.contains("'never-declared'"), error.getMessage)
    assert(error.getMessage.contains("ReferenceSites"), error.getMessage)
  }

  test("field lookups answer the declaration their node names") {
    val references = everyLookupNodeReferences
    val owned = everyLookupNode.model.entities.head
    val capturing = everyLookupNode.model.entities(1)
    val status = Field("status", "Status", ValueShape.EnumRef("appointment-status"))
    val gatesWindow =
      Enforcement.MinTimeBefore(
        "EARLY",
        "appointment",
        TemporalAnchor("status"),
        TimeAmount(3, TimeUnit.Hours)
      )
    assertEquals(references.ownerField(owned), Some(accountOwner))
    assertEquals(references.ownerField(invoice), None)
    val ownedLifecycle = owned.lifecycle.getOrElse(fail("the fixture entity has a lifecycle"))
    assertEquals(references.stateField(owned, ownedLifecycle), status)
    assertEquals(references.anchorField(reminder), status)
    assertEquals(references.anchorField(gatesWindow), status)
    assertEquals(
      references.conditionFields(reminder.copy(conditions = List(confirmedOnly))),
      List(ResolvedCondition(confirmedOnly, status))
    )
    assertEquals(
      references.ownerArgument(listInvoices),
      Some(ResolvedOwnerArgument(Access.Owner("ownerId", "invoice"), accountOwner))
    )
    assertEquals(
      references.ownerArgument(openInvoiceStatuses),
      Some(ResolvedOwnerArgument(Access.Owner("ownerId", "invoice"), accountOwner))
    )
    assertEquals(references.ownerArgument(rewrite), None)
    val invoiceStatus = invoice.fields.head
    assertEquals(
      references.captures(capturing, appointmentStatusCopy),
      List(ResolvedCapture(CapturedField("status", "status"), 0, status, invoiceStatus))
    )
    assertEquals(references.captures(capturing, invoiceStatus), Nil)
  }

  test("an identity reference or a forbidden capture answers no captures") {
    val references = everyLookupNodeReferences
    val identity = appointmentStatusCopy.copy(referenceSemantics =
      appointmentStatusCopy.referenceSemantics.map(semantics =>
        ReferenceSemantics.Identity(semantics.onDelete)
      )
    )
    val currentState = invoice.copy(
      recordKind = RecordKind.CurrentState,
      fields = invoice.fields :+ appointmentStatusCopy
    )
    val identityOwner = invoice.copy(fields = invoice.fields :+ identity)
    assertEquals(references.captures(identityOwner, identity), Nil)
    assertEquals(references.captures(currentState, appointmentStatusCopy), Nil)
  }

  test("a field lookup given a name or field its node does not hold throws naming it") {
    val references = everyLookupNodeReferences
    val missingAnchor =
      intercept[IllegalStateException](
        references.anchorField(reminder.copy(anchor = TemporalAnchor("missing")))
      )
    assert(missingAnchor.getMessage.contains("'appointment.missing'"), missingAnchor.getMessage)
    val missingArgument = intercept[IllegalStateException](
      references.ownerArgument(listInvoices.copy(access = Access.Owner("missing", "invoice")))
    )
    assert(
      missingArgument.getMessage.contains("'list-invoices.missing'"),
      missingArgument.getMessage
    )
    val foreignField = intercept[IllegalStateException](
      references.captures(invoice, appointmentStatusCopy)
    )
    assert(foreignField.getMessage.contains("'invoice.appointmentId'"), foreignField.getMessage)
    val foreignLifecycle = intercept[IllegalStateException](
      references.stateField(invoice, appointmentLifecycle)
    )
    assert(
      foreignLifecycle.getMessage.contains("'invoice.lifecycle'"),
      foreignLifecycle.getMessage
    )
  }

  test("a page reports each unresolved shows, triggers and uses entry in declaration order") {
    val command = UseCase.Command(
      id = "create-order",
      title = "Create order",
      ref = "CreateOrderCommand",
      description = Some("Creates an order."),
      effects = NonEmptyList.of(Effect.EmitEvent("OrderCreated"))
    )
    val query = UseCase.ExternalQuery(
      id = "find-order",
      title = "Find order",
      ref = "FindOrderQuery",
      description = Some("Finds an order."),
      result = ValueShape.Text()
    )
    val navigation = UseCase.Navigation(
      id = "orders-page",
      title = "Orders page",
      ref = "OrdersPage",
      description = Some("Shows orders."),
      route = "/orders"
    )
    def documentWith(page: UseCase): ContractDocument = ContractFixtures.initializedDocument.copy(
      domains = List(Domain("orders", None, None, List(command, query, page), Nil, Nil))
    )
    val danglingPage = navigation.copy(
      shows = List("missing-entity"),
      triggers = List(query.id, "missing-command"),
      uses = List(command.id, query.id, "missing-query")
    )

    assertEquals(
      ContractFixtures.findingsOf(documentWith(danglingPage)),
      List(
        ContractCode.UnknownEntityRef -> "domains[0].cases[2].shows",
        ContractCode.QueryInTriggers -> "domains[0].cases[2].triggers",
        ContractCode.UnknownCommandRef -> "domains[0].cases[2].triggers",
        ContractCode.CommandInUses -> "domains[0].cases[2].uses",
        ContractCode.UnknownQueryRef -> "domains[0].cases[2].uses"
      )
    )
    assertEquals(
      ContractFixtures.findingsOf(
        documentWith(navigation.copy(triggers = List(command.id), uses = List(query.id)))
      ),
      Nil
    )
  }

  test("a repeated enum id resolves lifecycle states against its first declaration") {
    def status(first: String, rest: String*): ContractEnum =
      ContractEnum(
        "ticket-status",
        "Status",
        "TicketStatus",
        "Where a ticket stands.",
        NonEmptyList(first, rest.toList).map(value =>
          EnumValue(value, value, value.capitalize, s"$value.")
        )
      )
    val ticket = Entity(
      "ticket",
      "Ticket",
      "Ticket",
      "A ticket.",
      List(Field("status", "Status", ValueShape.EnumRef("ticket-status"))),
      lifecycle = Some(
        Lifecycle(
          "status",
          "ticket-status",
          "open",
          List(Transition("close", NonEmptyList.of("open"), "closed", "TicketCloseCommand"))
        )
      ),
      recordKind = RecordKind.LifecycleRecord,
      visibility = Visibility.Authenticated
    )
    val contract = ContractFixtures.initializedDocument.copy(model =
      ContractModel(List(ticket), List(status("open", "closed"), status("draft", "done")))
    )
    assertEquals(unknown(contract), List(ContractCode.DuplicateEnumId -> "model.enums[1].id"))
  }
