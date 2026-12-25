package marcel.cli.contract.model

import cats.data.NonEmptyList
import marcel.cli.contract.*
import munit.FunSuite

final class RuleErrorNamesSpec extends FunSuite:
  import ContractFixtures.AppointmentCancellation.*

  test("a RuleErrors name is the UPPER_SNAKE code in PascalCase"):
    assertEquals(RuleErrorNames.name("CANCEL_WINDOW_CLOSED"), "CancelWindowClosed")
    assertEquals(RuleErrorNames.name("SLOT_TAKEN"), "SlotTaken")
    assertEquals(RuleErrorNames.name("PAID"), "Paid")
    assertEquals(RuleErrorNames.name("MIN_3_HOURS"), "Min3Hours")
    assertEquals(RuleErrorNames.name("HTTP_502_BAD"), "Http502Bad")

  test("blockingCodes skips warning rules and dedupes a shared code"):
    val document = documentOf(
      rule("cancel-window", RuleSeverity.Blocking, Enforcement.Validation("CANCEL_WINDOW_CLOSED")),
      rule(
        "cancel-workflow",
        RuleSeverity.Blocking,
        Enforcement.Workflow("cancel", "CANCEL_WINDOW_CLOSED")
      ),
      rule("soft", RuleSeverity.Warning, Enforcement.Validation("PREFER_MORNING"))
    )
    assertEquals(
      RuleErrorNames.blockingCodes(ContractFixtures.loadedContract(document)),
      List("CANCEL_WINDOW_CLOSED")
    )

  test("nameCollisions catches two codes that render one identifier"):
    val twoEnforcements = rule("d", RuleSeverity.Blocking, Enforcement.Validation("SLOT_TAKEN"))
      .copy(enforcement =
        NonEmptyList.of(Enforcement.Validation("SLOT_TAKEN"), Enforcement.Validation("FOO___BAR"))
      )
    val colliding = documentOf(
      rule("a", RuleSeverity.Blocking, Enforcement.Validation("FOO_BAR")),
      rule("b", RuleSeverity.Blocking, Enforcement.Validation("FOO__BAR")),
      rule("c", RuleSeverity.Blocking, Enforcement.Validation("SLOT_TAKEN")),
      twoEnforcements
    )
    assertEquals(
      RuleErrorNames
        .nameCollisions(colliding)
        .map((name, declarations) =>
          name -> declarations
            .map(declaration => (declaration.code, declaration.ruleId, declaration.path))
        ),
      List(
        "FooBar" -> List(
          ("FOO_BAR", "a", "domains[0].rules[0].enforcement.code"),
          ("FOO__BAR", "b", "domains[0].rules[1].enforcement.code"),
          ("FOO___BAR", "d", "domains[0].rules[3].enforcement[1].code")
        )
      )
    )
    assertEquals(RuleErrorNames.nameCollisions(documentOf()), Nil)
    assertEquals(
      RuleErrorNames.nameCollisions(
        documentOf(
          rule("a", RuleSeverity.Blocking, Enforcement.Validation("SLOT_TAKEN")),
          rule("b", RuleSeverity.Blocking, Enforcement.Workflow("cancel", "SLOT_TAKEN"))
        )
      ),
      Nil
    )
