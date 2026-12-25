package marcel.cli.drift

import io.circe.Json
import io.circe.syntax.*
import marcel.cli.contract.*
import marcel.cli.contract.model.*
import marcel.cli.inspection.inventory.*
import marcel.cli.report.*
import munit.FunSuite

class FieldDriftSpec extends FunSuite:
  private val source = SourceLocation("shared/Entities.scala", 7)
  private val shapes = ShapeLookup(ContractFixtures.emptyContract, Map.empty)

  private def drift(expected: List[Field], actual: List[ActualField]): List[Diagnostic] =
    FieldDrift.diagnostics(expected, actual, "model.entities[0].fields", source, shapes)

  private def title(required: Boolean): Field =
    Field("title", "Título", ValueShape.Text(), required = required)

  test("a name or order difference is the only finding, hiding the type checks") {
    val expected = List(title(required = true), Field("done", "Feito", ValueShape.Bool))
    val actual = List(ActualField("done", "Long", "Long"), ActualField("title", "Long", "Long"))
    assertEquals(
      drift(expected, actual),
      List(
        Diagnostic(
          DriftCode.ParameterOrderMismatch,
          "model.entities[0].fields",
          "Scala parameter names/order differ from the contract",
          expected = Some(List("title", "done").asJson),
          actual = Some(List("done", "title").asJson),
          source = Some(source)
        )
      )
    )
  }

  test("a required field typed Option is a type mismatch naming the Option") {
    assertEquals(
      drift(
        List(title(required = true)),
        List(ActualField("title", "Option[String]", "Option[String]"))
      ),
      List(
        Diagnostic(
          DriftCode.ParameterTypeMismatch,
          "model.entities[0].fields[0].type",
          "title has incompatible Scala type — expected String, found Option[String]",
          expected = Some(Json.fromString("String")),
          actual = Some(Json.fromString("Option[String]")),
          source = Some(source)
        )
      )
    )
  }

  test("an optional field not typed Option is a mismatch expecting Option") {
    assertEquals(
      drift(List(title(required = false)), List(ActualField("title", "String", "String"))),
      List(
        Diagnostic(
          DriftCode.ParameterTypeMismatch,
          "model.entities[0].fields[0].type",
          "title has incompatible Scala type — optional in the contract, required in Scala",
          expected = Some(Json.fromString("Option[String]")),
          actual = Some(Json.fromString("String")),
          source = Some(source)
        )
      )
    )
  }

  test("an optional field typed Option of the expected type conforms") {
    assertEquals(
      drift(
        List(title(required = false)),
        List(ActualField("title", "Option[String]", "Option[String]"))
      ),
      Nil
    )
  }

  test("an interval field conforms to its interval type, never to an endpoint type") {
    val period = Field("period", "Período", ValueShape.DateTimeInterval)
    assertEquals(
      drift(
        List(period),
        List(ActualField("period", "marcel.DateTimeInterval", "marcel.DateTimeInterval"))
      ),
      Nil
    )
    assertEquals(
      drift(List(period), List(ActualField("period", "Instant", "Instant"))),
      List(
        Diagnostic(
          DriftCode.ParameterTypeMismatch,
          "model.entities[0].fields[0].type",
          "period has incompatible Scala type — expected marcel.DateTimeInterval, found Instant",
          expected = Some(Json.fromString("marcel.DateTimeInterval")),
          actual = Some(Json.fromString("Instant")),
          source = Some(source)
        )
      )
    )
  }
