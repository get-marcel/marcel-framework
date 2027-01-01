package marcel.cli.scaffold

import marcel.cli.contract.model.*
import marcel.cli.inspection.inventory.{ActualSchemaLabel, AppContractSnapshot}
import munit.FunSuite

class ScalaIdentifierSpec extends FunSuite:
  test("render leaves an ordinary contract name untouched") {
    assertEquals(ScalaIdentifier.render("matchId"), "matchId")
    assertEquals(ScalaIdentifier.render("Prediction"), "Prediction")
    assertEquals(ScalaIdentifier.render("home_goals2"), "home_goals2")
  }

  test("render backticks a reserved word") {
    assertEquals(ScalaIdentifier.render("match"), "`match`")
    assertEquals(ScalaIdentifier.render("type"), "`type`")
    assertEquals(ScalaIdentifier.render("this"), "`this`")
    assertEquals(ScalaIdentifier.render("yield"), "`yield`")
    assertEquals(ScalaIdentifier.render("macro"), "`macro`")
    assertEquals(ScalaIdentifier.render("forSome"), "`forSome`")
  }

  test("render leaves a soft modifier alone, since it is a legal identifier everywhere emitted") {
    assertEquals(ScalaIdentifier.render("inline"), "inline")
    assertEquals(ScalaIdentifier.render("using"), "using")
    assertEquals(ScalaIdentifier.render("open"), "open")
  }

  test("render backticks anything that is not a plain alphanumeric identifier") {
    assertEquals(ScalaIdentifier.render(""), "``")
    assertEquals(ScalaIdentifier.render("_leading"), "`_leading`")
    assertEquals(ScalaIdentifier.render("with-dash"), "`with-dash`")
    assertEquals(ScalaIdentifier.render("2fast"), "`2fast`")
  }

  test("isPlainIdentifier answers what render decides") {
    assert(ScalaIdentifier.isPlainIdentifier("kickoffAt"))
    assert(!ScalaIdentifier.isPlainIdentifier("match"))
    assert(!ScalaIdentifier.isPlainIdentifier(""))
  }

  test("camel joins kebab-case words, lowering the first") {
    assertEquals(ScalaIdentifier.camel("cancel-by-client"), "cancelByClient")
    assertEquals(ScalaIdentifier.camel("Finish"), "finish")
    assertEquals(ScalaIdentifier.camel("--start--now"), "startNow")
    assertEquals(ScalaIdentifier.camel(""), "")
  }

  test("lowercaseFirst lowers only the first character") {
    assertEquals(ScalaIdentifier.lowercaseFirst("OrderStatus"), "orderStatus")
    assertEquals(ScalaIdentifier.lowercaseFirst("URL"), "uRL")
    assertEquals(ScalaIdentifier.lowercaseFirst(""), "")
  }

  test("schemaLabel is the label the Schema gives the entity, or its ref with an s") {
    val professionalService = Entity(
      "professional-service",
      "Professional service",
      "ProfessionalService",
      "A service assignment",
      visibility = Visibility.Authenticated
    )
    assertEquals(
      ScalaIdentifier.schemaLabel(professionalService, AppContractSnapshot()),
      "professionalServices"
    )
    assertEquals(
      ScalaIdentifier.schemaLabel(
        professionalService,
        AppContractSnapshot(schemaLabels =
          List(ActualSchemaLabel("ProfessionalService", "assignments"))
        )
      ),
      "assignments"
    )
  }

  test("scopeCase accepts kebab identifiers and rejects invalid scopes") {
    assertEquals(ScalaIdentifier.scopeCase("quality-review"), Some("QualityReview"))
    assertEquals(ScalaIdentifier.scopeCase("review2"), Some("Review2"))
    assertEquals(ScalaIdentifier.scopeCase("QualityReview"), None)
    assertEquals(ScalaIdentifier.scopeCase("quality--review"), None)
    assertEquals(ScalaIdentifier.scopeCase("-review"), None)
    assertEquals(ScalaIdentifier.scopeCase(""), None)
  }
