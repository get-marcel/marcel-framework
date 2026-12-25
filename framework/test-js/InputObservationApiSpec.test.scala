package generatedapp

import marcel.ui.Input
import munit.{FunSuite, Location}
import scala.compiletime.testing.{Error, typeCheckErrors}

class InputObservationApiSpec extends FunSuite:
  private def assertRejected(errors: List[Error], diagnostic: String)(using Location): Unit =
    assert(errors.exists(_.message.contains(diagnostic)), errors.map(_.message).mkString("\n"))

  test("text edit declarations preserve exact text on the current owner"):
    val initial = Input.Value.initial("seed").reset("seed")
    val edited = initial.updated(Input.Observation("  Draft  "))
    assertEquals(initial.value, "seed")
    assertEquals(edited.value, "  Draft  ")
    assert(edited.updated(Input.Observation("  Draft  ")) eq edited)
    assertEquals(edited.updated(Input.Observation("")).value, "")

  test("external consumers declare and apply edits without exposing their payload"):
    val supported = typeCheckErrors(
      """(observation: Input.Observation) => Input.Value.empty.updated(observation).value"""
    )
    assertEquals(supported, Nil)
    assertRejected(
      typeCheckErrors("""(observation: Input.Observation) => observation.value"""),
      "value value is not a member of marcel.ui.Input.Observation"
    )
    assertRejected(
      typeCheckErrors("""(observation: Input.Observation) => observation.intent"""),
      "value intent cannot be accessed"
    )
    assertRejected(
      typeCheckErrors("""Input.Observation.rejected"""),
      "method rejected cannot be accessed"
    )
    assertRejected(
      typeCheckErrors("""new Input.Observation(null)"""),
      "constructor Observation cannot be accessed"
    )
    assertRejected(
      typeCheckErrors("""(observation: Input.Observation) => observation.copy()"""),
      "value copy is not a member of marcel.ui.Input.Observation"
    )
    assertRejected(
      typeCheckErrors(
        """(observation: Input.Observation) => observation match
          case Input.Observation(raw) => raw"""
      ),
      "lacks an unapply or unapplySeq"
    )
