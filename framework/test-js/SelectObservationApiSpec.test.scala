package generatedapp

import marcel.ui.{Select, SelectError}
import munit.{FunSuite, Location}
import scala.compiletime.testing.{Error, typeCheckErrors}

class SelectObservationApiSpec extends FunSuite:
  private def assertRejected(errors: List[Error], diagnostic: String)(using Location): Unit =
    assert(errors.exists(_.message.contains(diagnostic)), errors.map(_.message).mkString("\n"))

  test("a choice observation wraps a typed selection and an invalid rejection"):
    val _ = Select.Observation[String](Right(Some("BRL")))
    assertEquals(
      typeCheckErrors("""Select.Observation[String](Left(SelectError.InvalidSelection))"""),
      Nil
    )

  test("external consumers cannot forge a validation observation or read its intent"):
    assertRejected(
      typeCheckErrors("""Select.Observation.missing[String]"""),
      "method missing cannot be accessed"
    )
    assertRejected(
      typeCheckErrors("""(o: Select.Observation[String]) => o.intent"""),
      "value intent cannot be accessed"
    )
    assertRejected(
      typeCheckErrors("""new Select.Observation[String](null)"""),
      "constructor Observation cannot be accessed"
    )
    assertRejected(
      typeCheckErrors("""(o: Select.Observation[String]) => o.copy()"""),
      "value copy is not a member"
    )
