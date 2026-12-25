package marcel.test

import app.{Copy, TranslatedFixture}
import io.circe.parser.decode
import io.circe.syntax.*
import marcel.i18n.*
import munit.FunSuite

import java.time.{LocalDate, YearMonth}

class TypedCopySpec extends FunSuite:

  private val november = YearMonth.of(2026, 11)

  private val ptBr = Messages.of(
    Locale.PtBr,
    Catalog(
      Locale.PtBr,
      Map(
        "Review: {period}" -> CatalogEntry.Text("Revisão: {period}"),
        "Review {subject} in {period}" -> CatalogEntry.Text("Revisão de {subject} em {period}"),
        "{visits} visits in {period}" -> CatalogEntry.Text("Em {period}, {visits} visitas"),
        "Due {due}" -> CatalogEntry.Text("Vence {due}")
      ),
      Map.empty
    )
  )

  test("a typed call renders in the bound locale with each placeholder's default format"):
    assertEquals(
      Copy.subjectReview("Ana", november)(using ptBr),
      "Revisão de Ana em novembro de 2026"
    )
    assertEquals(
      Copy.subjectReview("Ana", november)(using Messages.source),
      "Review Ana in November 2026"
    )
    assertEquals(Copy.reviewMonth(november)(using ptBr), "Revisão: novembro de 2026")
    assertEquals(Copy.reviewMonth(november)(using Messages.source), "Review: November 2026")

  test("Arg(value, format) overrides the default in the same position"):
    given Messages = ptBr
    assertEquals(
      Copy.subjectReview("Ana", Arg(november, DateFormat.ShortMonthYear)),
      "Revisão de Ana em nov de 2026"
    )
    assertEquals(Copy.reviewMonth(Arg(november, DateFormat.ShortMonthYear)), "Revisão: nov de 2026")
    assertEquals(
      Copy.reviewMonth(Arg(november, DateFormat.ShortMonthYear))(using Messages.source),
      "Review: Nov 2026"
    )

  test("arguments follow the declaration order wherever the translation puts them"):
    assertEquals(Copy.monthlyVisits(1234, november)(using ptBr), "Em nov de 2026, 1.234 visitas")
    assertEquals(
      Copy.monthlyVisits(1234, Arg(november, DateFormat.MonthYear))(using Messages.source),
      "1,234 visits in November 2026"
    )

  test("a date placeholder defaults to the full date and can read as its month"):
    val due = LocalDate.of(2026, 11, 20)
    assertEquals(Copy.dueOn(due)(using ptBr), "Vence 20/11/2026")
    assertEquals(Copy.dueOn(Arg(due, DateFormat.MonthYear))(using ptBr), "Vence novembro de 2026")
    assertEquals(Copy.dueOn(due)(using Messages.source), "Due Nov 20, 2026")

  test("message builds the locale-independent value, keeping the chosen formats"):
    assertEquals(
      Copy.subjectReview.message("Ana", Arg(november, DateFormat.ShortMonthYear)),
      TestMessages.text(
        "Review {subject} in {period}",
        "subject" -> Arg.Text("Ana"),
        "period" -> Arg.Month(november, DateFormat.ShortMonthYear)
      )
    )
    assertEquals(
      Copy.reviewMonth.message(november),
      TestMessages.text("Review: {period}", "period" -> Arg.Month(november, DateFormat.MonthYear))
    )

  test("a typed message survives the wire and renders the same afterwards"):
    val message = Copy.subjectReview.message("Ana", Arg(november, DateFormat.ShortMonthYear))
    val json = message.asJson
    assertEquals(
      json.hcursor.downField("args").downField("period").focus.map(_.noSpaces),
      Some("""{"kind":"text","value":"2026-11","monthFormat":"shortMonthYear"}""")
    )
    val decoded = decode[Message](json.noSpaces)
    assertEquals(decoded, Right(message))
    assertEquals(decoded.map(ptBr.render(_): String), Right("Revisão de Ana em nov de 2026"))

  test("a checkpoint on an older runtime reads a month argument as ISO text"):
    val extended = YearMonth.of(10000, 11)
    val message = Copy.reviewMonth.message(extended)
    val arg = message.asJson.hcursor.downField("args").downField("period")
    val oldDecoder = for
      kind <- arg.get[String]("kind")
      value <- kind match
        case "text" => arg.get[String]("value").map(Arg.Text(_))
        case other => Left(io.circe.DecodingFailure(s"unknown Arg kind: '$other'", arg.history))
    yield value
    assertEquals(oldDecoder, Right(Arg.Text("+10000-11")))
    assertEquals(arg.as[Arg], Right(Arg.Month(extended, DateFormat.MonthYear)))
    assertEquals(decode[Message](message.asJson.noSpaces), Right(message))

  test("a month arg with an unknown format or a day is refused on decode"):
    assert(decode[Arg]("""{"kind":"text","value":"2026-11","monthFormat":"date"}""").isLeft)
    assert(
      decode[Arg]("""{"kind":"text","value":"2026-11-20","monthFormat":"monthYear"}""").isLeft
    )
    assertEquals(
      decode[Arg]("""{"kind":"text","value":"2026-11","monthFormat":"monthYear"}"""),
      Right(Arg.Month(november, DateFormat.MonthYear))
    )
    assertEquals(
      decode[Arg]("""{"kind":"text","value":"2026-11"}"""),
      Right(Arg.Text("2026-11"))
    )

  test("the manifest registers a typed copy as an ordinary text entry"):
    assertEquals(
      Copy.definitions.byId("subjectReview"),
      Some(
        CopyEntry.Text(
          "subjectReview",
          "Review {subject} in {period}",
          None,
          List("subject", "period")
        )
      )
    )
    assertEquals(
      Copy.definitions.byId("monthlyVisits").map(_.key),
      Some("{visits} visits in {period}")
    )

  test("a value of the wrong type is a compile error, called directly or deferred"):
    val direct = compileErrors("""
      given marcel.i18n.Messages = marcel.i18n.Messages.source
      app.Copy.reviewMonth(3)
    """)
    assert(direct.contains("Cannot prove that Tuple1[Int]"), direct)
    val deferred = compileErrors("""app.Copy.subjectReview.message("Ana", 3)""")
    assert(deferred.contains("Cannot prove that"), deferred)
    val swapped = compileErrors(
      """app.Copy.subjectReview.message(java.time.YearMonth.of(2026, 11), "Ana")"""
    )
    assert(swapped.contains("Cannot prove that"), swapped)

  test("a format that does not apply to the value is a compile error"):
    val month = compileErrors(
      """marcel.i18n.Arg(java.time.YearMonth.of(2026, 11), marcel.i18n.DateFormat.Date)"""
    )
    assert(month.contains("Required: marcel.i18n.DateFormat[java.time.YearMonth]"), month)
    val declared = compileErrors(
      """marcel.i18n.param[java.time.YearMonth](marcel.i18n.DateFormat.Date)"""
    )
    assert(declared.contains("DateFormat[java.time.YearMonth]"), declared)
    val text = compileErrors("""marcel.i18n.param[String](marcel.i18n.DateFormat.MonthYear)""")
    assert(text.contains("Required: marcel.i18n.DateFormat[String]"), text)

  test("translated text as an argument is a compile error"):
    val errors = compileErrors(
      """app.Copy.subjectReview.message(app.TranslatedFixture.statusLabel, java.time.YearMonth.of(2026, 11))"""
    )
    assert(errors.contains("A typed copy argument is translated text"), errors)
    assertEquals(TranslatedFixture.statusLabel, "Pending")

  test("a typed call refuses transformed translated text, directly or deferred"):
    val direct = compileErrors("""
      given marcel.i18n.Messages = marcel.i18n.Messages.source
      app.Copy.subjectReview(app.TranslatedFixture.statusLabel.toLowerCase, java.time.YearMonth.of(2026, 11))
    """)
    assert(direct.contains("A typed copy receives translated text"), direct)
    val deferred = compileErrors("""
      app.Copy.subjectReview.message(s"${app.TranslatedFixture.statusLabel}", java.time.YearMonth.of(2026, 11))
    """)
    assert(deferred.contains("A typed copy receives translated text"), deferred)

  test("on the JVM a typed call needs a Messages bound by the caller"):
    val errors = compileErrors("""app.Copy.reviewMonth(java.time.YearMonth.of(2026, 11))""")
    assert(errors.contains("marcel.i18n.Messages"), errors)

  test("a declared placeholder set must match the sentence exactly"):
    val missing = compileErrors("""
      import marcel.i18n.*
      copy("Review {subject} in {period}", "subject" -> param[String])
    """)
    assert(missing.contains("uses {period} in the sentence but declares no parameter"), missing)
    val extra = compileErrors("""
      import marcel.i18n.*
      copy("Review {subject}", "subject" -> param[String], "period" -> param[Int])
    """)
    assert(extra.contains("declares {period}, which the sentence has no placeholder for"), extra)
    val twice = compileErrors("""
      import marcel.i18n.*
      copy("Review {subject}", "subject" -> param[String], "subject" -> param[String])
    """)
    assert(twice.contains("declares {subject} more than once"), twice)

  test("a typed copy is declared in app.Copy and nowhere else"):
    val errors = compileErrors("""
      import marcel.i18n.*
      copy("Review {subject}", "subject" -> param[String])
    """)
    assert(errors.contains("may only be declared in `app.Copy`"), errors)
