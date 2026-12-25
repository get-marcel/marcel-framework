package marcel.test

import io.circe.Json
import io.circe.syntax.*
import marcel.core.EnumName
import marcel.i18n.*
import munit.FunSuite

import java.time.{Instant, LocalDate}

/** `Message`/`Arg` as values: construction, keying, rendering through a catalog, and the wire codec
  * (these ride the event log, so a round-trip is load-bearing).
  */
class I18nMessageSpec extends FunSuite:

  private val ptBr = Messages.of(
    Locale.PtBr,
    Catalog(
      Locale.PtBr,
      Map(
        "Hello, {name}!" -> CatalogEntry.Text("Olá, {name}!"),
        "group" -> CatalogEntry.Text("grupo"),
        "verb|Open" -> CatalogEntry.Text("Abrir"),
        "{n} booking" -> CatalogEntry.Plural("{n} agendamento", "{n} agendamentos", None),
        "{n} guest" -> CatalogEntry
          .Plural("{n} convidado", "{n} convidados", Some("sem convidados"))
      ),
      Map(
        EnumName("BookingStatus") -> Map("Confirmed" -> "Confirmado"),
        EnumName("SpecStatus") -> Map("Confirmed" -> "Confirmado")
      )
    )
  )

  test("Message.apply builds a Text message with mapped args"):
    val message = Message(app.Copy.greeting, "name" -> "Ana")
    assertEquals(ptBr(message), "Olá, Ana!")
    assertEquals(
      message.asJson,
      Json.obj(
        "kind" -> "text".asJson,
        "source" -> "Hello, {name}!".asJson,
        "args" -> Json.obj("name" -> Json.obj("kind" -> "text".asJson, "value" -> "Ana".asJson))
      )
    )

  test("Arg.from maps every plain value shape"):
    assertEquals(Arg.from("x"), Arg.Text("x"))
    assertEquals(Arg.from(3), Arg.Number(BigDecimal(3)))
    assertEquals(Arg.from(3L), Arg.Number(BigDecimal(3)))
    assertEquals(Arg.from(2.5d), Arg.Number(BigDecimal(2.5)))
    assertEquals(Arg.from(BigDecimal("1.25")), Arg.Number(BigDecimal("1.25")))
    assertEquals(Arg.from(LocalDate.of(2026, 8, 20)), Arg.Date(LocalDate.of(2026, 8, 20)))
    assertEquals(Arg.from(Arg.Count(7)), Arg.Count(7))

  test("key is the source, prefixed by context when present"):
    assertEquals(TestMessages.text("Open").key, "Open")
    assertEquals(TestMessages.inContext("verb", TestMessages.text("Open")).key, "verb|Open")
    assertEquals(
      Message.plural(2, app.Copy.bookingCount).key,
      "{n} booking"
    )

  test("a translated message substitutes its placeholders"):
    assertEquals(
      ptBr(TestMessages.text("Hello, {name}!", "name" -> "Ana")),
      "Olá, Ana!"
    )

  test("a context-keyed message resolves through the prefixed key"):
    assertEquals(ptBr(TestMessages.inContext("verb", TestMessages.text("Open"))), "Abrir")

  test("a missing key renders the English source"):
    assertEquals(
      ptBr.render(TestMessages.text("Book an appointment")),
      "Book an appointment"
    )

  test("a pending entry renders the English source"):
    val catalog = Catalog(Locale.PtBr, Map("Save" -> CatalogEntry.Pending), Map.empty)
    assertEquals(
      Messages.of(Locale.PtBr, catalog).render(TestMessages.text("Save")),
      "Save"
    )

  test("plural picks one for 1 and other for many, with {n} injected"):
    assertEquals(
      ptBr.render(TestMessages.plural(1, "{n} booking", "{n} bookings")),
      "1 agendamento"
    )
    assertEquals(
      ptBr.render(TestMessages.plural(3, "{n} booking", "{n} bookings")),
      "3 agendamentos"
    )

  test("pt-BR uses the plural for zero when no zero form is given"):
    assertEquals(
      ptBr.render(TestMessages.plural(0, "{n} booking", "{n} bookings")),
      "0 agendamentos"
    )

  test("an explicit zero form wins at zero"):
    assertEquals(
      ptBr.render(TestMessages.plural(0, "{n} guest", "{n} guests")),
      "sem convidados"
    )

  test("a blank zero form is not a translation, so the count-0 form falls back"):
    // Only a human ever writes `zero`, and a half-written one used to render an EMPTY message at
    // count 0 and nowhere else — the one count nobody tests by hand.
    val catalog = Catalog(
      Locale.PtBr,
      Map("{n} guest" -> CatalogEntry.Plural("{n} convidado", "{n} convidados", Some("   "))),
      Map.empty
    )
    val messages = Messages.of(Locale.PtBr, catalog)
    assertEquals(
      messages.plural(0, app.Copy.guestCount),
      "0 convidados"
    )
    assertEquals(
      messages.plural(2, app.Copy.guestCount),
      "2 convidados"
    )

  test("a blank one or other form falls back to the English source, at every count"):
    val catalog = Catalog(
      Locale.PtBr,
      Map("{n} guest" -> CatalogEntry.Plural("  ", "{n} convidados", None)),
      Map.empty
    )
    val messages = Messages.of(Locale.PtBr, catalog)
    assertEquals(
      messages.plural(0, app.Copy.guestCount),
      "0 guests"
    )
    assertEquals(
      messages.plural(1, app.Copy.guestCount),
      "1 guest"
    )
    assertEquals(
      messages.plural(2, app.Copy.guestCount),
      "2 guests"
    )

  test("English keeps the plural form at zero"):
    assertEquals(
      Messages.source.render(
        TestMessages.plural(0, "{n} booking", "{n} bookings")
      ),
      "0 bookings"
    )

  test("an untranslated plural falls back to the English forms"):
    assertEquals(
      ptBr.render(TestMessages.plural(2, "{n} table", "{n} tables")),
      "2 tables"
    )

  /** The compiler refuses a mismatch at every anchored entry point, so this can only arrive through
    * a runtime-built message — one relayed from a server that renders a different version. The
    * renderer still has to leave the placeholder visible rather than blank it.
    */
  test("an unknown placeholder stays literal"):
    assertEquals(
      ptBr.render(TestMessages.text("Hello, {name}!", "other" -> "Ana")),
      "Olá, {name}!"
    )

  test("an argument value that looks like a placeholder is not substituted again"):
    // One pass over the template, not one pass per argument: what an argument renders to is
    // output, never a template.
    assertEquals(
      Messages.source.render(
        TestMessages.text("Hi {a}, {b}!", "a" -> "{b}", "b" -> "X")
      ),
      "Hi {b}, X!"
    )

  test("a six-argument message renders independently of the args map's iteration order"):
    // Six entries is where Scala's Map stops preserving insertion order, and every value here
    // names another placeholder — so a per-argument pass would produce a different string
    // depending on which argument it happened to visit first.
    assertEquals(
      Messages.source.render(
        TestMessages.text(
          "{a} {b} {c} {d} {e} {f}",
          "a" -> "{b}",
          "b" -> "{c}",
          "c" -> "{d}",
          "d" -> "{e}",
          "e" -> "{f}",
          "f" -> "{a}"
        )
      ),
      "{b} {c} {d} {e} {f} {a}"
    )

  test("an argument value carrying regex replacement syntax is inserted verbatim"):
    assertEquals(
      Messages.source.render(TestMessages.text("Path: {p}", "p" -> "$1\\x")),
      "Path: $1\\x"
    )

  test("a Translated arg goes through the catalog, unlike a Text arg"):
    // The distinction the variant exists for: framework wording is a key, an app identifier is a
    // finished value. Both sit in the same placeholder of the same sentence.
    val framework = TestMessages.text(
      "{entity}: at most 1 per {group}",
      "entity" -> "booking",
      "group" -> Arg.Translated("group")
    )
    assertEquals(ptBr(framework), "booking: at most 1 per grupo")
    val identifier =
      TestMessages.text(
        "{entity}: at most 1 per {group}",
        "entity" -> "booking",
        "group" -> "group"
      )
    assertEquals(ptBr(identifier), "booking: at most 1 per group")

  test("a Translated arg the catalog does not carry degrades to its own source"):
    assertEquals(
      ptBr(TestMessages.text("Per {group}", "group" -> Arg.Translated("cohort"))),
      "Per cohort"
    )

  test("args render through the locale format"):
    val message =
      TestMessages.text("Total: {amount}", "amount" -> Arg.Money(123450, "BRL"))
    assertEquals(ptBr(message), "Total: R$ 1.234,50")
    assertEquals(Messages.source(message), "Total: R$1,234.50")

  test("label reads the enums section, else the source label"):
    given EnumCopy[SpecStatus] = marcel.i18n.enumCopy[SpecStatus]
    assertEquals(ptBr.label(SpecStatus.Confirmed), "Confirmado")
    assertEquals(ptBr.label(SpecStatus.Cancelled), "Cancelled")

  test("enumLabel humanises the case name when the catalog has none"):
    assertEquals(ptBr.enumLabel(EnumName("BookingStatus"), "Confirmed"), "Confirmado")
    assertEquals(ptBr.enumLabel(EnumName("BookingStatus"), "AwaitingPayment"), "Awaiting payment")

  test("Arg round-trips through its codec"):
    val args: List[Arg] = List(
      Arg.Text("hi"),
      Arg.Translated("group"),
      Arg.Count(12),
      Arg.Number(BigDecimal("1.5")),
      Arg.Instant(Instant.ofEpochMilli(1_755_000_000_000L)),
      Arg.Date(LocalDate.of(2026, 8, 20)),
      Arg.Money(999, "BRL")
    )
    args.foreach(arg => assertEquals(arg.asJson.as[Arg], Right(arg)))

  test("Message round-trips through its codec"):
    val messages: List[Message] = List(
      TestMessages.text("Plain"),
      TestMessages.text("Hello, {name}!", "name" -> "Ana"),
      TestMessages.inContext("verb", TestMessages.text("Open")),
      TestMessages.plural(3, "{n} booking", "{n} bookings", "where" -> "Bar"),
      TestMessages.inContext("list", TestMessages.plural(0, "{n} guest", "{n} guests"))
    )
    messages.foreach(message => assertEquals(message.asJson.as[Message], Right(message)))

  test("an unknown Arg kind fails to decode"):
    assert(io.circe.parser.parse("""{"kind":"nope"}""").flatMap(_.as[Arg]).isLeft)

  test("Arg.from maps an Instant"):
    val moment = Instant.ofEpochMilli(1_755_000_000_000L)
    assertEquals(Arg.from(moment), Arg.Instant(moment))

  test("Message.plural builds a Plural message with mapped args"):
    assertEquals(
      Message.plural(
        3,
        app.Copy.bookingsAt,
        "where" -> "Bar"
      ),
      TestMessages.plural(
        3,
        "{n} booking at {where}",
        "{n} bookings at {where}",
        "where" -> Arg.Text("Bar")
      )
    )

  test("an instant rides the wire as epoch millis and money as cents plus currency"):
    // The persisted shape: an OperationError's message lands in the event log, and the Studio
    // reads it, so these field names are the contract.
    assertEquals(
      (Arg.Instant(Instant.ofEpochMilli(1_755_000_000_000L)): Arg).asJson,
      io.circe.Json.obj(
        "kind" -> io.circe.Json.fromString("instant"),
        "value" -> io.circe.Json.fromLong(1_755_000_000_000L)
      )
    )
    assertEquals(
      (Arg.Money(999, "BRL"): Arg).asJson,
      io.circe.Json.obj(
        "kind" -> io.circe.Json.fromString("money"),
        "cents" -> io.circe.Json.fromLong(999L),
        "currency" -> io.circe.Json.fromString("BRL")
      )
    )

  test("an Arg date that is not an ISO date fails to decode"):
    val failure =
      io.circe.parser.parse("""{"kind":"date","value":"20/08/2026"}""").flatMap(_.as[Arg])
    assert(failure.isLeft, failure)
    assert(failure.swap.toOption.get.getMessage().contains("20/08/2026"), failure)

  test("an unknown Message kind fails to decode"):
    assert(io.circe.parser.parse("""{"kind":"nope"}""").flatMap(_.as[Message]).isLeft)

  test("a message with no args and no context encodes without those keys"):
    // Every rejected command writes one of these to the log; empty maps and nulls would be pure
    // weight there.
    assertEquals(
      TestMessages.text("Save").asJson.hcursor.keys.map(_.toSet),
      Some(Set("kind", "source"))
    )
    assertEquals(
      Message
        .plural(2, app.Copy.bookingCount)
        .asJson
        .hcursor
        .keys
        .map(_.toSet),
      Some(Set("kind", "count", "one", "other"))
    )

  test("a plural entry found under a text key renders the English source"):
    // A catalog defect `validate` cannot see without the source code: rendering an arbitrary form
    // would be worse than falling back.
    val catalog = Catalog(
      Locale.PtBr,
      Map("Save" -> CatalogEntry.Plural("salvo", "salvos", None)),
      Map.empty
    )
    assertEquals(
      Messages.of(Locale.PtBr, catalog).render(TestMessages.text("Save")),
      "Save"
    )

  test("a text entry found under a plural key falls back to the English forms"):
    val catalog =
      Catalog(Locale.PtBr, Map("{n} booking" -> CatalogEntry.Text("agendamento")), Map.empty)
    val messages = Messages.of(Locale.PtBr, catalog)
    assertEquals(
      messages.plural(1, app.Copy.bookingCount),
      "1 booking"
    )
    assertEquals(
      messages.plural(4, app.Copy.bookingCount),
      "4 bookings"
    )

  test("English uses an explicit zero form too"):
    val catalog = Catalog(
      Locale.En,
      Map("{n} guest" -> CatalogEntry.Plural("{n} guest", "{n} guests", Some("no guests"))),
      Map.empty
    )
    assertEquals(
      Messages
        .of(Locale.En, catalog)
        .render(TestMessages.plural(0, "{n} guest", "{n} guests")),
      "no guests"
    )

  test("a plural renders its own args alongside the injected count"):
    // Message.plural would reject the unused {where} at compile time.
    assertEquals(
      ptBr.render(TestMessages.plural(2, "{n} booking", "{n} bookings", "where" -> "Bar")),
      "2 agendamentos"
    )
    assertEquals(
      Messages.source.render(
        TestMessages
          .plural(
            2,
            "{n} booking at {where}",
            "{n} bookings at {where}",
            "where" -> "Bar"
          )
      ),
      "2 bookings at Bar"
    )

  test("a blank catalog label falls back to the source label"):
    given EnumCopy[SpecStatus] = marcel.i18n.enumCopy[SpecStatus]
    val catalog =
      Catalog(Locale.PtBr, Map.empty, Map(EnumName("SpecStatus") -> Map("Confirmed" -> "")))
    val messages = Messages.of(Locale.PtBr, catalog)
    assertEquals(messages.label(SpecStatus.Confirmed), "Confirmed")

  test("a blank catalog enum label falls back to the humanised case name"):
    val catalog = Catalog(
      Locale.PtBr,
      Map.empty,
      Map(EnumName("BookingStatus") -> Map("AwaitingPayment" -> ""))
    )
    assertEquals(
      Messages.of(Locale.PtBr, catalog).enumLabel(EnumName("BookingStatus"), "AwaitingPayment"),
      "Awaiting payment"
    )

  test("an enum the catalog has no section for falls back case by case"):
    assertEquals(ptBr.enumLabel(EnumName("Unknown"), "NoShow"), "No show")

  test("Messages.source is English with an empty catalog"):
    assertEquals(Messages.source.locale, Locale.En)
    assertEquals(Messages.source.catalog, Catalog.empty(Locale.En))
    assertEquals(Messages.source.format.date(LocalDate.of(2026, 8, 20)), "Aug 20, 2026")

  test("Messages.of carries the locale, its catalog and its format table"):
    val catalog = Catalog(Locale.PtBr, Map("Save" -> CatalogEntry.Text("Salvar")), Map.empty)
    val messages = Messages.of(Locale.PtBr, catalog)
    assertEquals(messages.locale, Locale.PtBr)
    assertEquals(messages.catalog, catalog)
    assertEquals(messages.format.date(LocalDate.of(2026, 8, 20)), "20/08/2026")

enum SpecStatus:
  case Pending, Confirmed, Cancelled
