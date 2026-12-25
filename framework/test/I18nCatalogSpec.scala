package marcel.test

import io.circe.parser.parse
import io.circe.syntax.*
import marcel.core.EnumName
import marcel.i18n.*
import munit.FunSuite

/** The catalog file format: strict decoding, `null` as "to be translated", merge precedence, and
  * the validation rules `marcel i18n check` and the boot loader both lean on.
  */
class I18nCatalogSpec extends FunSuite:

  private def decode(json: String): Either[String, Catalog] =
    parse(json).left.map(_.getMessage).flatMap(_.as[Catalog].left.map(_.getMessage()))

  test("parse names WHICH way a file is unreadable"):
    assertEquals(
      Catalog.parse("not json at all").swap.toOption.map {
        case CatalogUnreadable.NotJson(_) => "not json"
        case CatalogUnreadable.NotACatalog(_) => "not a catalog"
      },
      Some("not json")
    )
    assertEquals(
      Catalog.parse("""{"locale":"pt-BR","surprise":{}}""").swap.toOption.map {
        case CatalogUnreadable.NotJson(_) => "not json"
        case CatalogUnreadable.NotACatalog(_) => "not a catalog"
      },
      Some("not a catalog")
    )
    assertEquals(
      Catalog.parse(Catalog.render(Catalog.empty(Locale.PtBr))),
      Right(Catalog.empty(Locale.PtBr))
    )

  test("a minimal catalog decodes with empty sections"):
    assertEquals(decode("""{"locale":"pt-BR"}"""), Right(Catalog.empty(Locale.PtBr)))

  test("locale is required"):
    assert(decode("""{"messages":{}}""").isLeft)

  test("an unknown locale tag fails"):
    assert(decode("""{"locale":"fr"}""").isLeft)

  test("an unknown top-level section fails, naming the offender"):
    val failure = decode("""{"locale":"pt-BR","message":{}}""")
    assert(failure.isLeft)
    assert(failure.swap.exists(_.contains("message")), failure)

  test("a string value decodes to Text, null to Pending, an object to Plural"):
    val decoded = decode(
      """{"locale":"pt-BR","messages":{
        |  "Save":"Salvar",
        |  "Cancel":null,
        |  "{n} booking":{"one":"{n} agendamento","other":"{n} agendamentos"}
        |}}""".stripMargin
    )
    assertEquals(
      decoded.map(_.messages),
      Right(
        Map(
          "Save" -> CatalogEntry.Text("Salvar"),
          "Cancel" -> CatalogEntry.Pending,
          "{n} booking" -> CatalogEntry.Plural("{n} agendamento", "{n} agendamentos", None)
        )
      )
    )

  test("a plural entry carries its optional zero form"):
    val decoded = decode(
      """{"locale":"pt-BR","messages":{"{n} guest":
        |{"one":"{n} convidado","other":"{n} convidados","zero":"sem convidados"}}}""".stripMargin
    )
    assertEquals(
      decoded.map(_.messages("{n} guest")),
      Right(CatalogEntry.Plural("{n} convidado", "{n} convidados", Some("sem convidados")))
    )

  test("a catalog round-trips through its codec"):
    val catalog = Catalog(
      Locale.PtBr,
      Map(
        "Save" -> CatalogEntry.Text("Salvar"),
        "Cancel" -> CatalogEntry.Pending,
        "{n} guest" -> CatalogEntry.Plural("{n} convidado", "{n} convidados", Some("zero"))
      ),
      Map(EnumName("BookingStatus") -> Map("Confirmed" -> "Confirmado"))
    )
    assertEquals(catalog.asJson.as[Catalog], Right(catalog))

  test("merge lets the overlay win"):
    val base = Catalog(Locale.PtBr, Map("Save" -> CatalogEntry.Text("Salvar")), Map.empty)
    val overlay = Catalog(Locale.PtBr, Map("Save" -> CatalogEntry.Text("Gravar")), Map.empty)
    assertEquals(Catalog.merge(base, overlay).messages("Save"), CatalogEntry.Text("Gravar"))

  test("a Pending overlay never erases a translated base entry"):
    val base = Catalog(Locale.PtBr, Map("Save" -> CatalogEntry.Text("Salvar")), Map.empty)
    val overlay = Catalog(Locale.PtBr, Map("Save" -> CatalogEntry.Pending), Map.empty)
    assertEquals(Catalog.merge(base, overlay).messages("Save"), CatalogEntry.Text("Salvar"))

  test("a Pending overlay is kept when the base has nothing"):
    val overlay = Catalog(Locale.PtBr, Map("Save" -> CatalogEntry.Pending), Map.empty)
    assertEquals(
      Catalog.merge(Catalog.empty(Locale.PtBr), overlay).messages("Save"),
      CatalogEntry.Pending
    )

  test("merge unions enum sections case by case"):
    val base =
      Catalog(Locale.PtBr, Map.empty, Map(EnumName("Status") -> Map("A" -> "Aa", "B" -> "Bb")))
    val overlay = Catalog(Locale.PtBr, Map.empty, Map(EnumName("Status") -> Map("B" -> "Be")))
    assertEquals(
      Catalog.merge(base, overlay).enums(EnumName("Status")),
      Map("A" -> "Aa", "B" -> "Be")
    )

  test("validate accepts matching placeholders"):
    val catalog =
      Catalog(Locale.PtBr, Map("Hi, {name}" -> CatalogEntry.Text("Oi, {name}")), Map.empty)
    assertEquals(Catalog.validate(catalog), Nil)

  test("validate flags an invented placeholder"):
    val catalog =
      Catalog(Locale.PtBr, Map("Hi, {name}" -> CatalogEntry.Text("Oi, {nome}")), Map.empty)
    assertEquals(
      Catalog.validate(catalog),
      List(CatalogProblem.PlaceholderMismatch("Hi, {name}", Set("name"), Set("nome")))
    )

  test("validate flags a dropped placeholder"):
    val catalog = Catalog(Locale.PtBr, Map("Hi, {name}" -> CatalogEntry.Text("Oi")), Map.empty)
    assertEquals(
      Catalog.validate(catalog),
      List(CatalogProblem.PlaceholderMismatch("Hi, {name}", Set("name"), Set.empty))
    )

  test("validate tolerates {n} appearing only in a plural form"):
    val catalog = Catalog(
      Locale.PtBr,
      Map("booking" -> CatalogEntry.Plural("{n} agendamento", "agendamentos", None)),
      Map.empty
    )
    assertEquals(Catalog.validate(catalog), Nil)

  test("validate flags an empty translation"):
    val catalog = Catalog(Locale.PtBr, Map("Save" -> CatalogEntry.Text("  ")), Map.empty)
    assertEquals(Catalog.validate(catalog), List(CatalogProblem.EmptyTranslation("Save")))

  test("validate flags an empty enum label"):
    val catalog = Catalog(Locale.PtBr, Map.empty, Map(EnumName("Status") -> Map("Draft" -> "")))
    assertEquals(
      Catalog.validate(catalog),
      List(CatalogProblem.EmptyEnumLabel(EnumName("Status"), "Draft"))
    )

  test("validate ignores pending entries"):
    val catalog = Catalog(Locale.PtBr, Map("Hi, {name}" -> CatalogEntry.Pending), Map.empty)
    assertEquals(Catalog.validate(catalog), Nil)

  test("placeholders extracts identifier tokens only"):
    assertEquals(Catalog.placeholders("{a} {b_1} {2bad} {} plain"), Set("a", "b_1"))

  test("every problem renders a readable line"):
    assert(CatalogProblem.PlaceholderMismatch("k", Set("a"), Set.empty).render.contains("{a}"))
    assert(CatalogProblem.EmptyTranslation("k").render.contains("'k'"))
    assert(CatalogProblem.EmptyEnumLabel(EnumName("E"), "C").render.contains("E.C"))

  test("a plural entry missing a form fails to decode"):
    assert(decode("""{"locale":"pt-BR","messages":{"{n} guest":{"one":"{n} convidado"}}}""").isLeft)

  test("Pending encodes as null and a zero-less plural omits the zero key"):
    // `marcel i18n translate` writes these files back, so the shape it emits is the format.
    assertEquals((CatalogEntry.Pending: CatalogEntry).asJson, io.circe.Json.Null)
    assertEquals(
      (CatalogEntry.Plural("um", "muitos", None): CatalogEntry).asJson.hcursor.keys.map(_.toSet),
      Some(Set("one", "other"))
    )
    assertEquals(
      (CatalogEntry.Plural("um", "muitos", Some("nenhum")): CatalogEntry).asJson.hcursor.keys
        .map(_.toSet),
      Some(Set("one", "other", "zero"))
    )

  test("a catalog always encodes all three sections"):
    assertEquals(
      Catalog.empty(Locale.PtBr).asJson.hcursor.keys.map(_.toSet),
      Some(Set("locale", "messages", "enums"))
    )

  test("merge takes the overlay's locale"):
    val merged = Catalog.merge(Catalog.empty(Locale.En), Catalog.empty(Locale.PtBr))
    assertEquals(merged.locale, Locale.PtBr)

  test("merge keeps a base enum section the overlay never mentions"):
    val base = Catalog(Locale.PtBr, Map.empty, Map(EnumName("A") -> Map("X" -> "Xis")))
    val overlay = Catalog(Locale.PtBr, Map.empty, Map(EnumName("B") -> Map("Y" -> "Ypsilon")))
    assertEquals(
      Catalog.merge(base, overlay).enums,
      Map(EnumName("A") -> Map("X" -> "Xis"), EnumName("B") -> Map("Y" -> "Ypsilon"))
    )

  test("validate flags a blank plural form"):
    val catalog =
      Catalog(Locale.PtBr, Map("guest" -> CatalogEntry.Plural("  ", "convidados", None)), Map.empty)
    assertEquals(Catalog.validate(catalog), List(CatalogProblem.EmptyTranslation("guest")))

  test("validate flags a blank zero form"):
    val catalog = Catalog(
      Locale.PtBr,
      Map("guest" -> CatalogEntry.Plural("convidado", "convidados", Some(""))),
      Map.empty
    )
    assertEquals(Catalog.validate(catalog), List(CatalogProblem.EmptyTranslation("guest")))

  test("validate checks the zero form's placeholders too"):
    val catalog = Catalog(
      Locale.PtBr,
      Map(
        "{n} guest" -> CatalogEntry
          .Plural("{n} convidado", "{n} convidados", Some("{count} convidados"))
      ),
      Map.empty
    )
    assertEquals(
      Catalog.validate(catalog),
      List(CatalogProblem.PlaceholderMismatch("{n} guest", Set("n"), Set("count")))
    )

  test("validate reports message problems by key, then enum problems"):
    val catalog = Catalog(
      Locale.PtBr,
      Map("b" -> CatalogEntry.Text(" "), "a" -> CatalogEntry.Text("")),
      Map(EnumName("Status") -> Map("Draft" -> ""))
    )
    assertEquals(
      Catalog.validate(catalog),
      List(
        CatalogProblem.EmptyTranslation("a"),
        CatalogProblem.EmptyTranslation("b"),
        CatalogProblem.EmptyEnumLabel(EnumName("Status"), "Draft")
      )
    )

  /** "Pending" is the state a half-translated app legitimately sits in, and three different shapes
    * mean it: the two `translate` scaffolds, and the blank a rejected translation leaves behind.
    * The merge rule and every "still to translate" report read this one function, so each shape has
    * a case here.
    */
  test("the two scaffolded shapes are pending"):
    assert(Catalog.isPendingEntry(CatalogEntry.Pending))
    assert(Catalog.isPendingEntry(CatalogEntry.PendingPlural))

  test("a blank text is pending, and any non-blank one is not"):
    assert(Catalog.isPendingEntry(CatalogEntry.Text("")))
    assert(Catalog.isPendingEntry(CatalogEntry.Text("   ")))
    assert(!Catalog.isPendingEntry(CatalogEntry.Text("Reservar")))

  test("a plural is pending until BOTH forms are filled, and zero never decides it"):
    assert(Catalog.isPendingEntry(CatalogEntry.Plural("", "{n} agendamentos", None)))
    assert(Catalog.isPendingEntry(CatalogEntry.Plural("{n} agendamento", "  ", None)))
    assert(
      !Catalog.isPendingEntry(CatalogEntry.Plural("{n} agendamento", "{n} agendamentos", None))
    )
    assert(
      !Catalog.isPendingEntry(
        CatalogEntry.Plural("{n} agendamento", "{n} agendamentos", Some(""))
      )
    )

  test("placeholders is empty for a template that has none"):
    assertEquals(Catalog.placeholders(""), Set.empty[String])
    assertEquals(Catalog.placeholders("no holes here"), Set.empty[String])

  test("a mismatch with no placeholders on either side renders empty sets"):
    assertEquals(
      CatalogProblem.PlaceholderMismatch("k", Set.empty, Set.empty).render,
      "key 'k': placeholders {} do not match the source's {}"
    )
