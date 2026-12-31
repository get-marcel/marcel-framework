package marcel.test

import cats.data.NonEmptyList
import marcel.core.EnumName
import marcel.i18n.*
import munit.FunSuite

class CatalogFileSpec extends FunSuite:

  private val status = EnumName("Status")
  private val source = CopyCatalog
    .of(
      List(
        CopyEntry.Text("signIn", "Sign in", None, Nil),
        CopyEntry.Plural("bookings", "{n} booking", "{n} bookings", None, Nil),
        CopyEntry.Enum("status", status, List(EnumCaseCopy("Open", "Open now")))
      )
    )
    .fold(problems => fail(problems.map(_.render).mkString("; ")), identity)

  private val translated = Catalog(
    Locale.PtBr,
    Map(
      "Sign in" -> CatalogEntry.Text("Entrar"),
      "{n} booking" -> CatalogEntry.Plural("{n} reserva", "{n} reservas", None)
    ),
    Map(status -> Map("Open" -> "Aberto"))
  )

  private def parsed(raw: String): CatalogFile =
    CatalogFile.parse(raw).fold(failure => fail(failure.render), identity)

  test("parse names WHICH way a file is unreadable"):
    def failureOf(raw: String) = CatalogFile.parse(raw).swap.toOption.map {
      case CatalogUnreadable.NotJson(_) => "not json"
      case CatalogUnreadable.NotACatalog(_) => "not a catalog"
    }
    assertEquals(failureOf("not json at all"), Some("not json"))
    assertEquals(failureOf("""{"locale":"pt-BR","surprise":{}}"""), Some("not a catalog"))
    assertEquals(
      failureOf("""{"locale":"pt-BR","sourceTexts":{"plurals":{"a":1}}}"""),
      Some("not a catalog")
    )

  test("the source texts are the plural's other form and the enum labels"):
    assertEquals(
      SourceTexts.of(source),
      SourceTexts(Map("{n} booking" -> "{n} bookings"), Map(status -> Map("Open" -> "Open now")))
    )

  test("a rendered file reads back the same, and the runtime reads its translations"):
    val file = CatalogFile(translated, SourceTexts.of(source))
    assertEquals(parsed(file.render), file)
    assertEquals(io.circe.parser.decode[Catalog](file.render), Right(translated))

  test("a source text section may leave out plurals or enums"):
    assertEquals(
      parsed("""{"locale":"pt-BR","sourceTexts":{"plurals":{"a":"b"}}}""").sourceTexts,
      SourceTexts(Map("a" -> "b"), Map.empty)
    )
    assertEquals(
      parsed("""{"locale":"pt-BR","sourceTexts":{"enums":{}}}""").sourceTexts,
      SourceTexts.empty
    )

  test("a file with nothing to record keeps the plain catalog format"):
    val empty = CatalogFile.empty(Locale.PtBr)
    assertEquals(
      empty.render,
      """{
        |  "locale": "pt-BR",
        |  "messages": {},
        |  "enums": {}
        |}
        |""".stripMargin
    )
    assertEquals(parsed(empty.render), empty)

  test("entries are written in the order of their keys"):
    val rendered = CatalogFile(
      Catalog(
        Locale.PtBr,
        Map("Zebra" -> CatalogEntry.Pending, "Book" -> CatalogEntry.Pending),
        Map.empty
      ),
      SourceTexts.empty
    ).render
    assert(rendered.indexOf("Book") < rendered.indexOf("Zebra"), rendered)

  test("a translation whose recorded English is the current one is complete"):
    assertEquals(CatalogCoverage.of(source, translated, SourceTexts.of(source)), Nil)

  test("a translation with no recorded English counts as current"):
    assertEquals(CatalogCoverage.of(source, translated, SourceTexts.empty), Nil)

  test("a plural and a label translated from other English are stale"):
    val before = SourceTexts(
      Map("{n} booking" -> "{n} reservations"),
      Map(status -> Map("Open" -> "Open"))
    )
    val coverage = CatalogCoverage.of(source, translated, before)
    assertEquals(
      coverage,
      List(
        CatalogCoverage.Stale("{n} booking", "bookings", "{n} reservations", "{n} bookings"),
        CatalogCoverage.Stale("enums.Status.Open", "status", "Open", "Open now")
      )
    )
    assert(coverage.head.render.contains("{n} reservations"), coverage.head.render)

  test("a plural with other placeholders is reported while its English is the current one"):
    val broken = translated.copy(messages =
      translated.messages.updated(
        "{n} booking",
        CatalogEntry.Plural("{n} reserva de {who}", "{n} reservas", None)
      )
    )
    assertEquals(
      CatalogCoverage.of(source, broken, SourceTexts.of(source)),
      List(
        CatalogCoverage.PlaceholderMismatch("{n} booking", "bookings", Set.empty, Set("n", "who"))
      )
    )

  test("findings follow the order of the definitions, then the entries nothing uses"):
    val catalog = Catalog(
      Locale.PtBr,
      Map("Sign in" -> CatalogEntry.Pending, "Gone" -> CatalogEntry.Text("Sumiu")),
      Map.empty
    )
    assertEquals(
      CatalogCoverage.of(source, catalog, SourceTexts.empty),
      List(
        CatalogCoverage.Pending("Sign in", "signIn"),
        CatalogCoverage.Missing("{n} booking", "bookings"),
        CatalogCoverage.Missing("enums.Status.Open", "status"),
        CatalogCoverage.Orphan("Gone")
      )
    )

  test("an app's copy reads back from its document"):
    val copy = AppCopy(NonEmptyList.of(Locale.PtBr, Locale.En), source)
    val decoded =
      AppCopy.decode(AppCopy.encode(copy)).fold(failure => fail(failure.render), identity)
    assertEquals(decoded.locales, copy.locales)
    assertEquals(decoded.definitions.entries, source.entries)

  test("a document without languages, or with unknown copy, is refused"):
    val document = AppCopy.encode(AppCopy(NonEmptyList.one(Locale.En), source))
    assert(AppCopy.decode(document.mapObject(_.remove("locales"))).isLeft)
    val future = document.deepMerge(
      io.circe.Json.obj("copy" -> io.circe.Json.obj("protocolVersion" -> io.circe.Json.fromInt(99)))
    )
    assertEquals(
      AppCopy.decode(future).left.toOption,
      Some(CopyCatalogUndecodable.UnsupportedProtocolVersion(99, CopyCatalog.ProtocolVersion))
    )

  test("English never needs a catalog"):
    def translatedLocales(first: Locale, others: Locale*) =
      AppCopy(NonEmptyList(first, others.toList), source).translatedLocales
    assertEquals(translatedLocales(Locale.En), Nil)
    assertEquals(translatedLocales(Locale.En, Locale.PtBr), List(Locale.PtBr))
