package marcel.cli.drift

import cats.data.NonEmptyList
import marcel.cli.compile.*
import marcel.cli.inspection.*
import marcel.cli.inspection.inventory.*
import marcel.cli.report.*
import munit.FunSuite

class AppConformanceSpec extends FunSuite:

  private val crashedRule: PassOutcome[List[Diagnostic]] = Left(
    InspectionFailure.ToolFailed(
      InspectionStage.Pass(Platform.ScalaJs, InspectionPass.FrontendBoundary),
      "boom"
    )
  )

  test("a crashed boundary rule is ignored by app scaffold and fails app verify with its stage") {
    val violation = Diagnostic(InspectionCode.DirectIoInHandler, "jvm/Handlers.scala", "io")
    val rules = RuleFindings(Right(List(violation)), crashedRule, Right(Nil), Right(Nil))
    assertEquals(
      AppConformance.surfacedRules(rules, SurfacedRuleSet.DomainWrites),
      Right(SurfacedRules(Nil, Nil))
    )
    AppConformance.surfacedRules(rules, SurfacedRuleSet.PublishGate) match
      case Left(failure) =>
        val report = failure.report(InspectingCommand.Contract)
        assertEquals(report.exitCode, 4)
        assertEquals(
          report.issues.map(_.message),
          List("FrontendBoundary inspection of scala-js TASTy failed: boom")
        )
      case other => fail(s"expected the crash to surface, got $other")
    val healthy = rules.copy(frontendBoundary = Right(Nil))
    assertEquals(
      AppConformance.surfacedRules(healthy, SurfacedRuleSet.PublishGate),
      Right(SurfacedRules(Nil, List(violation)))
    )
  }

  test("a crashed domain-write rule fails scaffold and verify, which both surface it") {
    val rules = RuleFindings(Right(Nil), Right(Nil), crashedRule, Right(Nil))
    assert(AppConformance.surfacedRules(rules, SurfacedRuleSet.DomainWrites).isLeft)
    assert(AppConformance.surfacedRules(rules, SurfacedRuleSet.PublishGate).isLeft)
  }

  private val misplacedSurface =
    Diagnostic(InspectionCode.ContractSurfaceOutsideShared, "jvm/Order.scala", "entity Order")
  private val boundaryViolation =
    Diagnostic(InspectionCode.FrontendBoundaryViolation, "js/pages/Page.scala", "dom")
  private val cleanRules =
    RuleFindings(Right(Nil), Right(List(boundaryViolation)), Right(Nil), Right(Nil))

  test("a surface outside shared/ is reported, plus boundary findings only on app verify") {
    val misplaced = InspectedApp(Left(NonEmptyList.one(misplacedSurface)), cleanRules)
    val checked = AppConformance.conform(misplaced, SurfacedRuleSet.PublishGate).left.map(_.issues)
    assertEquals(checked, Left(List(misplacedSurface, boundaryViolation)))
    val applied = AppConformance.conform(misplaced, SurfacedRuleSet.DomainWrites).left.map(_.issues)
    assertEquals(applied, Left(List(misplacedSurface)))
    assertEquals(
      AppConformance.conform(misplaced, SurfacedRuleSet.PublishGate).left.map(_.status),
      Left(ReportStatus.Conflict)
    )
  }

  test(
    "a crashed surfaced rule outranks a misplaced surface, and a clean snapshot passes through"
  ) {
    val crashedAndMisplaced =
      InspectedApp(
        Left(NonEmptyList.one(misplacedSurface)),
        cleanRules.copy(frontendBoundary = crashedRule)
      )
    assertEquals(
      AppConformance.conform(crashedAndMisplaced, SurfacedRuleSet.PublishGate).left.map(_.exitCode),
      Left(4)
    )
    val snapshot = AppContractSnapshot()
    assertEquals(
      AppConformance
        .conform(InspectedApp(Right(snapshot), cleanRules), SurfacedRuleSet.PublishGate),
      Right(
        InspectedForConformance(
          snapshot,
          SurfacedRules(Nil, List(boundaryViolation))
        )
      )
    )
  }
