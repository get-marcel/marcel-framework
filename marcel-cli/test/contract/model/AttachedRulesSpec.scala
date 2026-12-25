package marcel.cli.contract.model

import cats.data.{NonEmptyList, NonEmptySet}
import marcel.cli.contract.*
import munit.FunSuite

/** Pins which rules attach to a lifecycle transition. */
class AttachedRulesSpec extends FunSuite:

  private def domain(id: String, rules: List[Rule]): Domain =
    Domain(id, Some(id.capitalize), None, Nil, rules, Nil)

  private def rule(id: String, first: Enforcement, rest: Enforcement*): Rule =
    Rule(
      id,
      id,
      None,
      List("cancel-booking"),
      RuleSeverity.Blocking,
      NonEmptyList(first, rest.toList)
    )

  private def advisory(id: String): Rule =
    Rule(id, id, None, List("cancel-booking"), RuleSeverity.Warning, Enforcement.Advisory)

  private val cancelWindow = advisory("cancel-until-three-hours")

  private val status = ContractEnum(
    "booking-status",
    "Status",
    "BookingStatus",
    "Where a booking stands.",
    NonEmptyList
      .of("confirmed", "cancelled", "completed")
      .map(id => EnumValue(id, id, id.capitalize, s"$id."))
  )

  private val cancel =
    Transition("cancel", NonEmptyList.of("confirmed"), "cancelled", "BookingCancelCommand")

  private val complete =
    Transition("complete", NonEmptyList.of("confirmed"), "completed", "BookingCompleteCommand")

  private def attachedRuleIds(transition: Transition, domains: List[Domain]): List[String] =
    val booking = Entity(
      "booking",
      "Booking",
      "Booking",
      "A booking.",
      List(Field("status", "Status", ValueShape.EnumRef(status.id))),
      lifecycle = Some(Lifecycle("status", status.id, "confirmed", List(transition, complete))),
      recordKind = RecordKind.LifecycleRecord,
      visibility = Visibility.Authenticated
    )
    val document = ContractFixtures.initializedDocument.copy(
      model = ContractModel(List(booking), List(status)),
      domains = commands :: domains
    )
    ContractFixtures.loadedContract(document).attachedRules(transition).map(_.id)

  private def owning(id: String, ref: String, transitionId: String): UseCase.Command =
    UseCase.Command(
      id,
      id,
      ref,
      description = Some(s"Runs $id."),
      args = List(Field("bookingId", "Booking", ValueShape.Reference("booking"))),
      access = Access.Authenticated,
      effects = NonEmptyList.one(Effect.Transition("booking", transitionId))
    )

  private val commands = Domain(
    "booking-commands",
    None,
    None,
    List(
      owning("cancel-booking", "CancelBookingCommand", "cancel"),
      owning("complete-booking", "CompleteBookingCommand", "complete")
    ),
    Nil,
    Nil
  )

  private def withRules(rules: Rule*): List[Domain] =
    List(domain("bookings", cancelWindow :: rules.toList))

  test("attachedRules on a transition with no rules and nothing targeting it is empty") {
    assertEquals(attachedRuleIds(cancel, Nil), Nil)
  }

  test("attachedRules returns the transition's own rules when nothing targets it") {
    val transition = cancel.copy(rules = List(cancelWindow.id))
    assertEquals(attachedRuleIds(transition, withRules()), List(cancelWindow.id))
  }

  test("attachedRules picks up workflow enforcement that targets the transition id") {
    val workflowRule = rule("owner-can-cancel", Enforcement.Workflow("cancel", "OWNER_ONLY"))
    assertEquals(attachedRuleIds(cancel, withRules(workflowRule)), List("owner-can-cancel"))
  }

  test("attachedRules ignores workflow enforcement aimed at another transition") {
    val elsewhere = rule("complete-needs-payment", Enforcement.Workflow("complete", "PAID"))
    assertEquals(attachedRuleIds(cancel, withRules(elsewhere)), Nil)
  }

  test("attachedRules ignores non-workflow enforcement of every kind") {
    val nonWorkflow = List(
      rule("validated", Enforcement.Validation("BAD_INPUT")),
      rule("invariant", Enforcement.Invariant("NO_OVERLAP", List("booking"))),
      rule(
        "write-constraint",
        Enforcement.WriteConstraint(
          "FROZEN",
          "booking",
          NonEmptySet.of(ContractMutationVerb.Update),
          Nil
        )
      ),
      rule("access", Enforcement.AccessRule("validated", "DENIED")),
      advisory("advisory")
    )
    assertEquals(attachedRuleIds(cancel, withRules(nonWorkflow*)), Nil)
  }

  test("attachedRules matches a rule whose workflow enforcement is one of several") {
    val mixed = rule(
      "cancel-window",
      Enforcement.Validation("TOO_LATE"),
      Enforcement.Workflow("cancel", "TOO_LATE")
    )
    assertEquals(attachedRuleIds(cancel, withRules(mixed)), List("cancel-window"))
  }

  test("attachedRules lists own rules before workflow-attached ones") {
    val attached = rule("owner-can-cancel", Enforcement.Workflow("cancel", "OWNER_ONLY"))
    val transition = cancel.copy(rules = List(cancelWindow.id))
    assertEquals(
      attachedRuleIds(transition, withRules(attached)),
      List(cancelWindow.id, "owner-can-cancel")
    )
  }

  test("attachedRules collects workflow rules from every domain, in domain order") {
    val local = rule("cancel-window", Enforcement.Workflow("cancel", "TOO_LATE"))
    val elsewhere = rule("owner-can-cancel", Enforcement.Workflow("cancel", "OWNER_ONLY"))
    val domains = List(domain("bookings", List(local)), domain("back-office", List(elsewhere)))
    assertEquals(attachedRuleIds(cancel, domains), List("cancel-window", "owner-can-cancel"))
  }

  test("attachedRules reports a rule listed on both sides exactly once") {
    val attached = rule("cancel-window", Enforcement.Workflow("cancel", "TOO_LATE"))
    val transition = cancel.copy(rules = List("cancel-window"))
    assertEquals(
      attachedRuleIds(transition, List(domain("bookings", List(attached)))),
      List("cancel-window")
    )
  }
