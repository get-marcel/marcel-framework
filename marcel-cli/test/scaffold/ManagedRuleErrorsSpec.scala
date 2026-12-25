package marcel.cli.scaffold

import cats.data.NonEmptySet
import marcel.cli.contract.*
import marcel.cli.contract.model.*
import marcel.cli.workspace.*
import munit.FunSuite

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

final class ManagedRuleErrorsSpec extends FunSuite:
  import ContractFixtures.AppointmentCancellation.*

  test("rejectionCode answers every enforcement variant but the advisory one"):
    assertEquals(Enforcement.Validation("A").rejectionCode, Some("A"))
    assertEquals(Enforcement.Invariant("B", Nil).rejectionCode, Some("B"))
    assertEquals(
      Enforcement
        .WriteConstraint("C", "booking", NonEmptySet.of(ContractMutationVerb.Update), Nil)
        .rejectionCode,
      Some("C")
    )
    assertEquals(Enforcement.Workflow("cancel", "D").rejectionCode, Some("D"))
    assertEquals(Enforcement.AccessRule("owner", "E").rejectionCode, Some("E"))
    assertEquals(
      Enforcement
        .MinTimeBefore("F", "booking", TemporalAnchor("startAt"), TimeAmount(3, TimeUnit.Hours))
        .rejectionCode,
      Some("F")
    )
    assertEquals(Enforcement.Advisory.rejectionCode, None)

  test("render emits one val per blocking code, sorted"):
    val rendered = ManagedRuleErrors.renderBody(
      ContractFixtures.loadedContract(
        documentOf(
          rule("slot", RuleSeverity.Blocking, Enforcement.Validation("SLOT_TAKEN")),
          rule(
            "cancel",
            RuleSeverity.Blocking,
            Enforcement.MinTimeBefore(
              "CANCEL_WINDOW_CLOSED",
              "appointment",
              TemporalAnchor("startAt"),
              TimeAmount(3, TimeUnit.Hours)
            )
          )
        )
      )
    )
    assertEquals(
      rendered,
      """package app

/** The error code of every blocking rule in the AppContract. Reject with `RuleErrors.<Name>`
  * instead of retyping the code the contract already declares.
  *
  * `inline` so the val's type is its literal: `marcel app describe` and the `WriteConstraint.on`
  * extractor read the code off that type.
  */
object RuleErrors:
  inline val CancelWindowClosed = "CANCEL_WINDOW_CLOSED"
  inline val SlotTaken = "SLOT_TAKEN"
"""
    )

  test("render answers a bodiless object when the contract has no blocking rule"):
    val rendered =
      ManagedRuleErrors.renderBody(
        ContractFixtures.loadedContract(
          documentOf(rule("a", RuleSeverity.Warning, Enforcement.Advisory))
        )
      )
    assert(rendered.endsWith("object RuleErrors\n"), rendered)

  test("refresh writes the file, rewrites it when a rule changes, and is idempotent"):
    val workspace = WorkspaceLayout(Files.createTempDirectory("rule-errors"))
    Files.createDirectories(workspace.resolve("shared")): Unit
    val target = workspace.resolve("shared/RuleErrors.scala")

    val first =
      documentOf(rule("slot", RuleSeverity.Blocking, Enforcement.Validation("SLOT_TAKEN")))
    assertEquals(
      ManagedRuleErrors.file
        .refresh(workspace, ContractFixtures.loadedContract(first))
        .map(_.path),
      List("shared/RuleErrors.scala")
    )
    assert(read(target).contains("""inline val SlotTaken = "SLOT_TAKEN""""))
    assertEquals(
      ManagedRuleErrors.file.refresh(workspace, ContractFixtures.loadedContract(first)),
      Nil
    )

    val second = documentOf(rule("late", RuleSeverity.Blocking, Enforcement.Validation("TOO_LATE")))
    assertEquals(
      ManagedRuleErrors.file.refresh(workspace, ContractFixtures.loadedContract(second)).size,
      1
    )
    val after = read(target)
    assert(after.contains("""inline val TooLate = "TOO_LATE""""), after)
    assert(!after.contains("SlotTaken"), after)

  test("refresh reports the stale file without writing it when write is off"):
    val workspace = WorkspaceLayout(Files.createTempDirectory("rule-errors-check"))
    Files.createDirectories(workspace.resolve("shared")): Unit
    val document =
      documentOf(rule("slot", RuleSeverity.Blocking, Enforcement.Validation("SLOT_TAKEN")))
    assertEquals(
      ManagedRuleErrors.file
        .staleDiagnostics(workspace, ContractFixtures.loadedContract(document))
        .size,
      1
    )
    assert(!Files.exists(workspace.resolve("shared/RuleErrors.scala")))

  private def read(path: Path): String = Files.readString(path, StandardCharsets.UTF_8)
