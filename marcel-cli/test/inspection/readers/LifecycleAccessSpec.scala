package marcel.cli.inspection.readers

import cats.data.{NonEmptyList, NonEmptySet}
import io.circe.syntax.*
import marcel.cli.compile.*
import marcel.cli.contract.*
import marcel.cli.contract.model.*
import marcel.cli.drift.*
import marcel.cli.inspection.*
import marcel.cli.inspection.inventory.*
import marcel.cli.report.*
import munit.FunSuite

/** Covers lifecycle access extraction and contract comparison. */
final class LifecycleAccessSpec extends FunSuite:

  private val appSource =
    """package app

import java.time.Instant
import marcel.core.*
import marcel.entity.*
import marcel.policy.*
import marcel.rules.*

object AppAccess:
  enum AppScope extends MarcelScope:
    case Admin, Editor

enum TicketStatus:
  case Draft, Approved

case class AdminTicket(id: String, createdAt: Instant, updatedAt: Instant, status: TicketStatus)
    extends Entity[AdminTicket]

object AdminTicket extends MarcelEntityCompanion[AdminTicket]:
  val approve = transition[AdminTicket, TicketStatus](
    "approve",
    from = TicketStatus.Draft,
    to = TicketStatus.Approved,
    access = AccessRule.requireScope[Any, AdminTicket](AppAccess.AppScope.Admin),
    guard = Transitions.noGuard[AdminTicket]
  )
  given workflow: Transitions[AdminTicket, TicketStatus] =
    Transitions[AdminTicket, TicketStatus](_.status)(initial = TicketStatus.Draft, approve)(
      terminal = Set(TicketStatus.Approved)
    )

case class EditorTicket(id: String, createdAt: Instant, updatedAt: Instant, status: TicketStatus)
    extends Entity[EditorTicket]

object EditorTicket extends MarcelEntityCompanion[EditorTicket]:
  val approve = transition[EditorTicket, TicketStatus](
    "approve",
    from = TicketStatus.Draft,
    to = TicketStatus.Approved,
    access = AccessRule.requireScope[Any, EditorTicket](AppAccess.AppScope.Editor)
  )
  given workflow: Transitions[EditorTicket, TicketStatus] =
    Transitions[EditorTicket, TicketStatus](_.status)(initial = TicketStatus.Draft, approve)(
      terminal = Set(TicketStatus.Approved)
    )

case class BothScopesTicket(id: String, createdAt: Instant, updatedAt: Instant, status: TicketStatus)
    extends Entity[BothScopesTicket]

object BothScopesTicket extends MarcelEntityCompanion[BothScopesTicket]:
  val approve = transition[BothScopesTicket, TicketStatus](
    "approve",
    from = TicketStatus.Draft,
    to = TicketStatus.Approved,
    access = AccessRule
      .requireAllScopes[Any, BothScopesTicket](AppAccess.AppScope.Admin, AppAccess.AppScope.Editor)
  )
  given workflow: Transitions[BothScopesTicket, TicketStatus] =
    Transitions[BothScopesTicket, TicketStatus](_.status)(initial = TicketStatus.Draft, approve)(
      terminal = Set(TicketStatus.Approved)
    )

case class ComputedScopeTicket(id: String, createdAt: Instant, updatedAt: Instant, status: TicketStatus)
    extends Entity[ComputedScopeTicket]

object ComputedScopeTicket extends MarcelEntityCompanion[ComputedScopeTicket]:
  private val chosenScope: AppAccess.AppScope = AppAccess.AppScope.Admin
  val approve = transition[ComputedScopeTicket, TicketStatus](
    "approve",
    from = TicketStatus.Draft,
    to = TicketStatus.Approved,
    access = AccessRule.requireScope[Any, ComputedScopeTicket](chosenScope)
  )
  given workflow: Transitions[ComputedScopeTicket, TicketStatus] =
    Transitions[ComputedScopeTicket, TicketStatus](_.status)(initial = TicketStatus.Draft, approve)(
      terminal = Set(TicketStatus.Approved)
    )

case class ComposedTicket(id: String, createdAt: Instant, updatedAt: Instant, status: TicketStatus)
    extends Entity[ComposedTicket]

object ComposedTicket extends MarcelEntityCompanion[ComposedTicket]:
  val approve = transition[ComposedTicket, TicketStatus](
    "approve",
    from = TicketStatus.Draft,
    to = TicketStatus.Approved,
    access = AccessRule
      .requireScope[Any, ComposedTicket](AppAccess.AppScope.Admin)
      .and(AccessRule.when[Any, Any, ComposedTicket](_ => true))
  )
  given workflow: Transitions[ComposedTicket, TicketStatus] =
    Transitions[ComposedTicket, TicketStatus](_.status)(initial = TicketStatus.Draft, approve)(
      terminal = Set(TicketStatus.Approved)
    )

object TicketAccess:
  transparent inline def either[C](
      first: AccessRule[Any, Any, C, String],
      second: AccessRule[Any, Any, C, String]
  ): AccessRule[Any, Any, C, String] =
    first.or(second)

case class HelperTicket(id: String, createdAt: Instant, updatedAt: Instant, status: TicketStatus)
    extends Entity[HelperTicket]

object HelperTicket extends MarcelEntityCompanion[HelperTicket]:
  val approve = transition[HelperTicket, TicketStatus](
    "approve",
    from = TicketStatus.Draft,
    to = TicketStatus.Approved,
    access = TicketAccess.either(
      AccessRule.requireScope[Any, HelperTicket](AppAccess.AppScope.Admin),
      AccessRule.requireScope[Any, HelperTicket](AppAccess.AppScope.Editor)
    )
  )
  given workflow: Transitions[HelperTicket, TicketStatus] =
    Transitions[HelperTicket, TicketStatus](_.status)(initial = TicketStatus.Draft, approve)(
      terminal = Set(TicketStatus.Approved)
    )

object TicketPolicies:
  val canApprove: AccessRule[Any, Any, CustomTicket, Any] =
    AccessRule.when[Any, Any, CustomTicket](_ => true)

case class CustomTicket(id: String, createdAt: Instant, updatedAt: Instant, status: TicketStatus)
    extends Entity[CustomTicket]

object CustomTicket extends MarcelEntityCompanion[CustomTicket]:
  val approve = transition[CustomTicket, TicketStatus](
    "approve",
    from = TicketStatus.Draft,
    to = TicketStatus.Approved,
    access = TicketPolicies.canApprove
  )
  given workflow: Transitions[CustomTicket, TicketStatus] =
    Transitions[CustomTicket, TicketStatus](_.status)(initial = TicketStatus.Draft, approve)(
      terminal = Set(TicketStatus.Approved)
    )

enum ModeStatus:
  case Draft, Approved, Done, Closed

case class ModeTicket(id: String, createdAt: Instant, updatedAt: Instant, status: ModeStatus)
    extends Entity[ModeTicket]

object ModeTicket extends MarcelEntityCompanion[ModeTicket]:
  val anyOf = transition[ModeTicket, ModeStatus](
    "any-of",
    from = ModeStatus.Draft,
    to = ModeStatus.Approved,
    access = AccessRule
      .requireAnyScope[Any, ModeTicket](AppAccess.AppScope.Admin, AppAccess.AppScope.Editor)
  )
  val allOf = transition[ModeTicket, ModeStatus](
    "all-of",
    from = ModeStatus.Approved,
    to = ModeStatus.Done,
    access = AccessRule
      .requireAllScopes[Any, ModeTicket](AppAccess.AppScope.Admin, AppAccess.AppScope.Editor)
  )
  val orOf = transition[ModeTicket, ModeStatus](
    "or-of",
    from = ModeStatus.Done,
    to = ModeStatus.Closed,
    access = AccessRule
      .requireScope[Any, ModeTicket](AppAccess.AppScope.Admin)
      .or(AccessRule.requireScope[Any, ModeTicket](AppAccess.AppScope.Editor))
  )
  given workflow: Transitions[ModeTicket, ModeStatus] =
    Transitions[ModeTicket, ModeStatus](_.status)(
      initial = ModeStatus.Draft,
      anyOf,
      allOf,
      orOf
    )(terminal = Set(ModeStatus.Closed))
"""

  private lazy val actual: AppContractSnapshot =
    AppWorkspace.inspect("marcel-lifecycle-access", Platform.Jvm)(
      "shared/access.scala" -> AppWorkspace.accessStub,
      "shared/workflow.scala" -> AppWorkspace.workflowStub,
      "shared/Entities.scala" -> appSource
    )

  private def lifecycle(entityRef: String): ActualLifecycle =
    actual.lifecycles
      .find(_.entityRef == entityRef)
      .getOrElse(fail(s"$entityRef lifecycle missing"))

  private def kebab(value: String): String =
    value.replaceAll("([a-z0-9])([A-Z])", "$1-$2").toLowerCase(java.util.Locale.ROOT)

  private def documentFor(entityRef: String, access: Access): ContractDocument =
    val status = ContractEnum(
      "ticket-status",
      "Estado",
      "TicketStatus",
      "Estado do chamado.",
      NonEmptyList.of(
        EnumValue("draft", "Rascunho", "Draft", "Em aberto."),
        EnumValue("approved", "Aprovado", "Approved", "Aprovado.")
      )
    )
    val ticket = Entity(
      kebab(entityRef),
      "Chamado",
      entityRef,
      "Um chamado.",
      List(Field("status", "Estado", ValueShape.EnumRef("ticket-status"))),
      lifecycle = Some(
        Lifecycle(
          "status",
          "ticket-status",
          "draft",
          List(
            Transition(
              "approve",
              NonEmptyList.of("draft"),
              "approved",
              s"${entityRef}ApproveCommand",
              access
            )
          )
        )
      ),
      recordKind = RecordKind.LifecycleRecord,
      visibility = Visibility.Authenticated
    )
    ContractFixtures.initializedDocument.copy(model =
      ContractModel(
        List(ticket),
        List(status),
        List(
          Role("admin", "Admin", "admin", "Administra o app."),
          Role("editor", "Editor", "editor", "Edita chamados.")
        )
      )
    )

  private def actualFor(entityRef: String): AppContractSnapshot =
    val source = SourceLocation("shared/Entities.scala", 1)
    val entity =
      ActualEntity(entityRef, List(ActualField("status", "TicketStatus", "TicketStatus")), source)
    AppContractSnapshot(
      entities = List(entity),
      enums = List(ActualEnum("TicketStatus", List("Draft", "Approved"), source)),
      schemaLabels = List(ActualSchemaLabel(entityRef, "tickets")),
      lifecycles = List(lifecycle(entityRef))
    )

  test("requireScope transition access round-trips through extraction and the diff") {
    assertEquals(
      lifecycle("AdminTicket").transitions.map(_.access),
      List(ActualAccess.Scoped(NonEmptySet.of("admin"), ScopeMode.All))
    )
    val issues = ContractDiff.compare(
      ContractFixtures.loadedContract(
        documentFor("AdminTicket", Access.Scoped(NonEmptyList.of("admin"), ScopeMode.All))
      ),
      actualFor("AdminTicket")
    )
    assertEquals(issues, Nil)
  }

  test("a scope-set mismatch is detected; one scope under any-of is no mode mismatch") {
    val found = actualFor("EditorTicket")
    val scopeMismatch = ContractDiff
      .compare(
        ContractFixtures.loadedContract(
          documentFor("EditorTicket", Access.Scoped(NonEmptyList.of("admin"), ScopeMode.All))
        ),
        found
      )
      .filter(_.code == DriftCode.LifecycleAccessMismatch)
    assertEquals(scopeMismatch.map(_.severity), List(Severity.Error))
    assertEquals(
      scopeMismatch.map(_.path),
      List("model.entities[0].lifecycle.transitions[0].access")
    )
    val singleScopeAnyOf = ContractDiff
      .compare(
        ContractFixtures.loadedContract(
          documentFor("EditorTicket", Access.Scoped(NonEmptyList.of("editor"), ScopeMode.Any))
        ),
        found
      )
      .filter(_.code == DriftCode.LifecycleAccessMismatch)
    assertEquals(singleScopeAnyOf, Nil)
  }

  test("two scopes under all-of mismatch a contract that admits any of them") {
    def accessMismatches(mode: ScopeMode): List[String] =
      ContractDiff
        .compare(
          ContractFixtures.loadedContract(
            documentFor("BothScopesTicket", Access.Scoped(NonEmptyList.of("admin", "editor"), mode))
          ),
          actualFor("BothScopesTicket")
        )
        .filter(_.code == DriftCode.LifecycleAccessMismatch)
        .map(_.path)
    assertEquals(
      accessMismatches(ScopeMode.Any),
      List("model.entities[0].lifecycle.transitions[0].access")
    )
    assertEquals(accessMismatches(ScopeMode.All), Nil)
  }

  test("a computed transition scope is an access mismatch that explains the unreadable scope") {
    val mismatches = ContractDiff
      .compare(
        ContractFixtures.loadedContract(
          documentFor("ComputedScopeTicket", Access.Scoped(NonEmptyList.of("admin")))
        ),
        actualFor("ComputedScopeTicket")
      )
      .filter(_.code == DriftCode.LifecycleAccessMismatch)
    assertEquals(
      mismatches.map(issue => (issue.path, issue.actual)),
      List(
        "model.entities[0].lifecycle.transitions[0].access" ->
          Some((ActualAccess.UnreadableScope: ActualAccess).asJson)
      )
    )
    assert(mismatches.forall(_.hint.exists(_.contains("computed scope"))), mismatches)
  }

  test("a composed transition rule is custom; its mismatch hints to move it to a use case") {
    val mismatches = ContractDiff
      .compare(
        ContractFixtures.loadedContract(
          documentFor("ComposedTicket", Access.Scoped(NonEmptyList.of("admin")))
        ),
        actualFor("ComposedTicket")
      )
      .filter(_.code == DriftCode.LifecycleAccessMismatch)
    assertEquals(
      mismatches.map(issue => (issue.path, issue.actual)),
      List(
        "model.entities[0].lifecycle.transitions[0].access" ->
          Some((ActualAccess.Custom: ActualAccess).asJson)
      )
    )
    assert(
      mismatches.forall(_.hint.exists(_.contains("declare a transition effect for this edge"))),
      mismatches
    )
  }

  test("the custom transition hint's remedy loads, unlike custom access on an unowned edge") {
    val canApprove = Rule(
      "can-approve",
      "Quem aprova",
      None,
      List("approve-ticket"),
      RuleSeverity.Blocking,
      Enforcement.AccessRule("can-approve", "CANNOT_APPROVE")
    )
    val approveTicket = UseCase.Command(
      "approve-ticket",
      "Aprovar",
      "ApproveTicketCommand",
      NonEmptyList.one(Effect.Transition("composed-ticket", "approve")),
      args = List(Field("ticketId", "Chamado", ValueShape.Reference("composed-ticket"))),
      access = Access.Custom(canApprove.id)
    )
    def withRule(document: ContractDocument, rule: Rule, cases: List[UseCase]): ContractDocument =
      document.copy(domains = List(Domain("tickets", None, None, cases, List(rule), Nil)))
    val advisory =
      canApprove.copy(appliesTo = Nil, enforcement = NonEmptyList.one(Enforcement.Advisory))
    val customOnEdge =
      withRule(documentFor("ComposedTicket", Access.Custom(advisory.id)), advisory, Nil)
    val customOnEdgeIssues = ContractFixtures.issuesOf(customOnEdge)
    assert(
      customOnEdgeIssues.exists(_.code == ContractCode.TransitionWithoutOwner),
      customOnEdgeIssues
    )
    val drivenEdge = withRule(
      documentFor("ComposedTicket", Access.Authenticated),
      canApprove,
      List(approveTicket)
    )
    val lifecycleCodes = ContractDiff
      .compare(ContractFixtures.loadedContract(drivenEdge), actualFor("ComposedTicket"))
      .map(_.code)
      .filter(code =>
        code == DriftCode.LifecycleAccessMismatch ||
          code == DriftCode.DecorativePolicyOnOwnedTransition
      )
    assertEquals(lifecycleCodes, List(DriftCode.DecorativePolicyOnOwnedTransition))
  }

  test("any/all scope modes and multi-scope sets are captured on transitions") {
    assertEquals(
      lifecycle("ModeTicket").transitions.map(value => value.id -> value.access).toMap,
      Map(
        "any-of" -> ActualAccess.Scoped(NonEmptySet.of("admin", "editor"), ScopeMode.Any),
        "all-of" -> ActualAccess.Scoped(NonEmptySet.of("admin", "editor"), ScopeMode.All),
        "or-of" -> ActualAccess.Scoped(NonEmptySet.of("admin", "editor"), ScopeMode.Any)
      )
    )
  }

  test("an inline helper as transition access is read through the edge call's bindings") {
    val bothRoles = NonEmptyList.of("admin", "editor")
    assertEquals(
      lifecycle("HelperTicket").transitions.map(_.access),
      List(ActualAccess.Scoped(NonEmptySet.of("admin", "editor"), ScopeMode.Any))
    )
    val issues = ContractDiff.compare(
      ContractFixtures.loadedContract(
        documentFor("HelperTicket", Access.Scoped(bothRoles, ScopeMode.Any))
      ),
      actualFor("HelperTicket")
    )
    assertEquals(issues, Nil)
  }

  test("unreadable transition access stays a review warning, never a silent pass or an error") {
    assertEquals(
      lifecycle("CustomTicket").transitions.map(_.access),
      List(ActualAccess.Custom)
    )
    val canApprove =
      Rule("can-approve", "Quem aprova", None, Nil, RuleSeverity.Blocking, Enforcement.Advisory)
    val customAccess = documentFor("CustomTicket", Access.Custom(canApprove.id))
      .copy(domains = List(Domain("tickets", None, None, Nil, List(canApprove), Nil)))
    val issues = ContractDiff.compare(
      // TRANSITION_WITHOUT_OWNER rejects it; nothing loaded reaches this.
      ContractFixtures.resolvedOnlyContract(customAccess),
      actualFor("CustomTicket")
    )
    assertEquals(
      issues.map(issue => issue.code -> issue.severity),
      List(DriftCode.UninspectableLifecycleAccess -> Severity.Warning)
    )
  }
