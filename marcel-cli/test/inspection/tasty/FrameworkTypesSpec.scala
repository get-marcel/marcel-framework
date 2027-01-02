package marcel.cli.inspection.tasty

import marcel.cli.contract.model.*
import munit.FunSuite

import scala.compiletime.constValue
import scala.deriving.Mirror

class FrameworkTypesSpec extends FunSuite:

  test("a direction shifts by the minus/plus hop and the before/after step") {
    assertEquals(TemporalBuilderHop.Shift(TemporalDirection.Before).member, "minus")
    assertEquals(TemporalBuilderHop.Shift(TemporalDirection.After).member, "plus")
    assertEquals(TemporalStepKind.Shift(TemporalDirection.Before).member, "before")
    assertEquals(TemporalStepKind.Shift(TemporalDirection.After).member, "after")
    assertEquals(TemporalStepKind.AtDeadline.member, "atDeadline")
  }

  test("a hop is called on its receiver and a step on the Step module") {
    assertEquals(TemporalBuilderHop.Shift(TemporalDirection.Before).call, ".minus")
    assertEquals(TemporalBuilderHop.Emit.call, ".emit")
    assertEquals(TemporalStepKind.Shift(TemporalDirection.After).call, "Step.after")
    assertEquals(TemporalStepKind.AtDeadline.call, "Step.atDeadline")
  }

  test("a shift's rendered member reads back to the same direction") {
    TemporalDirection.values.foreach { direction =>
      val hop = TemporalBuilderHop.Shift(direction)
      assertEquals(
        FrameworkTypes.TemporalBuilderForms
          .get(s"${FrameworkMarker.TemporalRuleBuilder.fullName}.${hop.member}"),
        Some(hop),
        clues(direction)
      )
      val step = TemporalStepKind.Shift(direction)
      assertEquals(
        FrameworkTypes.TemporalStepForms.get(s"marcel.rules.Step.${step.member}"),
        Some(step),
        clues(direction)
      )
    }
  }

  test("hop and step values list every shift direction once") {
    assertEquals(
      TemporalBuilderHop.values.collect { case TemporalBuilderHop.Shift(direction) => direction },
      TemporalDirection.values.toList
    )
    assertEquals(
      TemporalStepKind.values.collect { case TemporalStepKind.Shift(direction) => direction },
      TemporalDirection.values.toList
    )
    assertEquals(TemporalBuilderHop.values.distinct, TemporalBuilderHop.values)
    assertEquals(TemporalStepKind.values.distinct, TemporalStepKind.values)
  }

  test("hop and step values cover every enum case") {
    assertEquals(
      TemporalBuilderHop.values.map(_.ordinal).toSet,
      (0 until caseCount[TemporalBuilderHop]).toSet
    )
    assertEquals(
      TemporalStepKind.values.map(_.ordinal).toSet,
      (0 until caseCount[TemporalStepKind]).toSet
    )
  }

  test("a hop's duration is minus's or plus's 'd', a step's is before's or after's") {
    import TemporalDirection.{After, Before}
    def parameter(method: String): FrameworkParameter = FrameworkMethod(method).parameter("d")
    assertEquals(
      FrameworkTypes.shiftDuration(Before),
      parameter("marcel.rules.TemporalRuleBuilder.minus")
    )
    assertEquals(
      FrameworkTypes.shiftDuration(After),
      parameter("marcel.rules.TemporalRuleBuilder.plus")
    )
    assertEquals(FrameworkTypes.stepDuration(Before), parameter("marcel.rules.Step.before"))
    assertEquals(FrameworkTypes.stepDuration(After), parameter("marcel.rules.Step.after"))
  }

  test("a Conflict's code is read from its apply, constructor and copy, and from an invariant") {
    assertEquals(
      FrameworkTypes.ErrorCodeParameters.collect {
        case (parameter, OperationErrorVariant.Conflict) => parameter
      },
      List(
        FrameworkMethod("marcel.core.OperationError.Conflict.apply").parameter("code"),
        FrameworkMethod("marcel.core.OperationError.Conflict.<init>").parameter("code"),
        FrameworkMethod("marcel.core.OperationError.Conflict.copy").parameter("code"),
        FrameworkMethod("marcel.rules.InvariantEntry.code").parameter("code")
      )
    )
  }

  test("a method drops module-owner dollars, so either spelling is the same method") {
    assertEquals(FrameworkMethod("marcel.rules.Step$.before").fullName, "marcel.rules.Step.before")
    assertEquals(
      FrameworkMethod("marcel.rules.Step$.before"),
      FrameworkMethod("marcel.rules.Step.before")
    )
    assertNotEquals(
      FrameworkMethod("marcel.rules.Step$.before"),
      FrameworkMethod("marcel.rules.Step.after")
    )
  }

  test("a method's parameter is that name on that method") {
    val duration = FrameworkMethod("marcel.rules.Step$.before").parameter("d")
    assertEquals(duration, FrameworkParameter(FrameworkMethod("marcel.rules.Step.before"), "d"))
    assertEquals(duration.name, "d")
  }

  private inline def caseCount[A](using mirror: Mirror.SumOf[A]): Int =
    constValue[Tuple.Size[mirror.MirroredElemTypes]]
