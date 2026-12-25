package marcel.test

import marcel.i18n.{CopyPlural, CopyText}
import munit.FunSuite

import java.nio.file.{Files, Path}

/** What the DECLARATION and USE macros refuse, spelled out at the call site.
  *
  * These are the checks that used to be `marcel i18n check`'s TASTy walk, and then briefly a
  * compile-time filesystem writer. They are now local decisions over one expression: a literal, a
  * `{placeholder}` name, an enum case, the fields of the enclosing object.
  *
  * A DECLARATION is legal in one place only (`app.Copy`, or the framework's own `FrameworkCopy`),
  * and a `compileErrors` snippet is never at that address — so the shape rules below are asserted
  * on snippets that abort on their own diagnostic before the address is judged, and every positive
  * case reads a definition off the fixture `app.Copy`. The completeness rule itself is a pure
  * function over a list of declarations (`CopyMacro.manifestProblems`), unit-tested in
  * `CopyManifestRuleSpec`.
  */
class CopyMacroSpec extends FunSuite:

  test("a source that is not a literal is a compile error"):
    val errors = compileErrors("""
      import marcel.i18n.copy
      val computed: String = "Hello" + "!"
      copy(computed)
    """)
    assert(errors.contains("needs a literal English string"), errors)

  test("an empty source is a compile error"):
    val errors = compileErrors("""
      import marcel.i18n.copy
      copy("")
    """)
    assert(errors.contains("non-empty English sentence"), errors)

  /** The declared TYPE is the check: `copy(...)` is transparent, so what it inferred for a manifest
    * field is what every use site is then judged against. Read off `app.Copy`, because that is the
    * one address where a declaration may be written at all.
    */
  test("a source with no placeholders declares no arguments"):
    val signIn: CopyText[EmptyTuple] = app.Copy.signIn
    assertEquals(signIn.placeholders, Nil)

  test("placeholders become the definition's argument names, in order"):
    val booked: CopyText["who" *: "when" *: EmptyTuple] = app.Copy.booked
    assertEquals(booked.placeholders, List("who", "when"))

  test("a repeated placeholder is one argument"):
    val twice: CopyText["name" *: EmptyTuple] = app.Copy.nameTwice
    assertEquals(twice.placeholders, List("name"))

  test("something that opens a brace and is not a placeholder is a compile error"):
    val errors = compileErrors("""
      import marcel.i18n.copy
      copy("At most {1st} guests")
    """)
    assert(errors.contains("is not a"), errors)
    assert(errors.contains("{1st}"), errors)

  test("a context that is not a literal is a compile error"):
    val errors = compileErrors("""
      import marcel.i18n.copy
      val computed: String = "ve" + "rb"
      copy("Open", context = computed)
    """)
    assert(errors.contains("literal"), errors)

  test("an empty context is a compile error"):
    val errors = compileErrors("""
      import marcel.i18n.copy
      copy("Open", context = "")
    """)
    assert(errors.contains("context cannot be empty"), errors)

  test("a plural whose forms declare different placeholders is a compile error"):
    val errors = compileErrors("""
      import marcel.i18n.plural
      plural(one = "{n} booking for {who}", other = "{n} bookings")
    """)
    assert(errors.contains("different placeholders"), errors)

  test("{n} is injected, so it is not one of a plural's arguments"):
    val count: CopyPlural[EmptyTuple] = app.Copy.bookingCount
    assertEquals(count.placeholders, Nil)

  test("a plural's other arguments are declared, and must agree across both forms"):
    val count: CopyPlural["where" *: EmptyTuple] = app.Copy.bookingsAt
    assertEquals(count.placeholders, List("where"))

  test("a plural needs both forms non-empty"):
    val errors = compileErrors("""
      import marcel.i18n.plural
      plural(one = "{n} booking", other = "")
    """)
    assert(errors.contains("non-empty"), errors)

  test("an enum label that is not a literal is a compile error"):
    val errors = compileErrors("""
      import marcel.i18n.{EnumCopy, enumCopy, withLabels}
      enum Currency:
        case BRL, USD
      val computed: String = "Brazilian " + "real"
      enumCopy[Currency].withLabels(Currency.BRL -> computed)
    """)
    assert(errors.contains("literal"), errors)

  test("an empty enum label is a compile error"):
    val errors = compileErrors("""
      import marcel.i18n.{EnumCopy, enumCopy, withLabels}
      enum Currency:
        case BRL, USD
      enumCopy[Currency].withLabels(Currency.BRL -> "")
    """)
    assert(errors.contains("cannot be empty"), errors)

  test("overriding the same case twice is a compile error"):
    val errors = compileErrors("""
      import marcel.i18n.{EnumCopy, enumCopy, withLabels}
      enum Currency:
        case BRL, USD
      enumCopy[Currency].withLabels(Currency.BRL -> "Real", Currency.BRL -> "Brazilian real")
    """)
    assert(errors.contains("more than once"), errors)

  /** The override is keyed by the NAME of the symbol on the left, so anything that is not a case of
    * the enum is keyed by the name of the expression instead: `alias -> "Real"` used to be recorded
    * as an override of a case called `alias`, which the duplicate check could then never see, and
    * `values(0) -> "Real"` used to run app code during expansion.
    */
  test("an alias of a case is not a case"):
    val errors = compileErrors("""
      import marcel.i18n.{EnumCopy, enumCopy, withLabels}
      enum Currency:
        case BRL, USD
      val alias = Currency.BRL
      enumCopy[Currency].withLabels(alias -> "Brazilian real")
    """)
    assert(errors.contains("written out"), errors)

  test("a computed enum value is not a case"):
    val errors = compileErrors("""
      import marcel.i18n.{EnumCopy, enumCopy, withLabels}
      enum Currency:
        case BRL, USD
      enumCopy[Currency].withLabels(Currency.values(0) -> "Brazilian real")
    """)
    assert(errors.contains("written out"), errors)

  test("a case named through an import is still the case"):
    val errors = compileErrors("""
      import marcel.i18n.{EnumCopy, enumCopy, withLabels}
      enum Currency:
        case BRL, USD
      import Currency.*
      enumCopy[Currency].withLabels(BRL -> "Brazilian real", BRL -> "Real")
    """)
    // Resolved as the CASE, which is why the duplicate is the diagnostic and not the shape.
    assert(errors.contains("more than once"), errors)

  test("a value of another enum does not type-check as an override"):
    val errors = compileErrors("""
      import marcel.i18n.{EnumCopy, enumCopy, withLabels}
      enum Currency:
        case BRL, USD
      enum Weekday:
        case Mon, Tue
      enumCopy[Currency].withLabels(Weekday.Mon -> "Monday")
    """)
    assert(errors.nonEmpty, errors)

  test("a placeholder with no argument is a compile error naming it"):
    val errors = compileErrors("""
      import marcel.i18n.Message
      Message(app.Copy.greeting)
    """)
    assert(errors.contains("{name}"), errors)
    assert(errors.contains("no such argument"), errors)

  test("an argument with no placeholder is a compile error naming it"):
    val errors = compileErrors("""
      import marcel.i18n.Message
      Message(app.Copy.signIn, "name" -> "Ana")
    """)
    assert(errors.contains("{name}"), errors)
    assert(errors.contains("no {name} placeholder"), errors)

  test("the same argument supplied twice is a compile error"):
    val errors = compileErrors("""
      import marcel.i18n.Message
      Message(app.Copy.greeting, "name" -> "Ana", "name" -> "Bea")
    """)
    assert(errors.contains("more than once"), errors)

  test("arguments may be supplied in any order"):
    val errors = compileErrors("""
      import marcel.i18n.Message
      Message(app.Copy.booked, "when" -> "today", "who" -> "Ana")
    """)
    assertEquals(errors, "")

  /** The pair's VALUE used to be read as its name whenever the name itself was not a literal, so
    * `computed -> "name"` satisfied `{name}` with an argument called something else entirely — the
    * one shape where the check passed while checking nothing.
    */
  test("an argument name that is not a literal is a compile error, even when the value spells it"):
    val errors = compileErrors("""
      import marcel.i18n.Message
      val computed: String = "na" + "me"
      Message(app.Copy.greeting, computed -> "name")
    """)
    assert(errors.contains("argument NAME must be a literal"), errors)

  test("an explicit tuple is the same pair, and its literal name is read"):
    val errors = compileErrors("""
      import marcel.i18n.Message
      Message(app.Copy.greeting, ("name", "Ana"))
    """)
    assertEquals(errors, "")

  test("a splatted sequence cannot be checked, so it is refused"):
    val errors = compileErrors("""
      import marcel.i18n.{ArgValue, Message}
      val args: Seq[(String, ArgValue)] = Seq("name" -> "Ana")
      Message(app.Copy.greeting, args*)
    """)
    assert(errors.contains("written out"), errors)

  test("supplying the plural count explicitly is a compile error"):
    val errors = compileErrors("""
      import marcel.i18n.Message
      Message.plural(2L, app.Copy.bookingCount, "n" -> 2)
    """)
    assert(errors.contains("{n}"), errors)
    assert(errors.contains("injects"), errors)

  test("every ArgValue variant is accepted"):
    val errors = compileErrors("""
      import marcel.i18n.{Arg, Message}
      Message(
        app.Copy.everyArgValue,
        "a" -> "text",
        "b" -> 1,
        "c" -> 2L,
        "d" -> 3.5d,
        "e" -> BigDecimal("1.25"),
        "f" -> java.time.Instant.EPOCH,
        "g" -> java.time.LocalDate.of(2026, 8, 20),
        "h" -> Arg.Money(999, "BRL")
      )
    """)
    assertEquals(errors, "")

  test("a value that is not an ArgValue is rejected by typing"):
    val errors = compileErrors("""
      import marcel.i18n.Message
      Message(app.Copy.greeting, "name" -> Set(1, 2))
    """)
    assert(errors.nonEmpty, errors)

  test("an enum label passed as an argument is a compile error naming the placeholder"):
    val errors = compileErrors("""
      import marcel.i18n.{Message, Messages}
      import app.Copy.given
      Message(app.Copy.greeting, "name" -> Messages.source.label(app.FixtureStatus.Pending))
    """)
    assert(errors.contains("Message(...) passes translated text as {name}"), errors)
    assert(errors.contains("pick it with `match`"), errors)

  test("a rendered definition passed as an argument is a compile error"):
    val errors = compileErrors("""
      import marcel.i18n.{Message, Messages}
      Message(app.Copy.greeting, "name" -> Messages.source(app.Copy.signIn))
    """)
    assert(errors.contains("passes translated text as {name}"), errors)

  test("translated text aliased through a val is still refused"):
    val errors = compileErrors("""
      import marcel.i18n.{Message, Messages}
      val label = Messages.source(app.Copy.signIn)
      Message(app.Copy.greeting, "name" -> label)
    """)
    assert(errors.contains("passes translated text as {name}"), errors)

  test("translated text from another compilation unit is still refused"):
    val errors = compileErrors("""
      import marcel.i18n.Message
      Message(app.Copy.greeting, "name" -> app.TranslatedFixture.statusLabel)
    """)
    assert(errors.contains("passes translated text as {name}"), errors)

  test("translated text wrapped in Arg.Text or Arg.from is refused naming the placeholder"):
    val wrapped = compileErrors("""
      import marcel.i18n.{Arg, Message}
      Message(app.Copy.greeting, "name" -> Arg.Text(app.TranslatedFixture.statusLabel))
    """)
    assert(wrapped.contains("Message(...) passes translated text as {name}"), wrapped)
    val converted = compileErrors("""
      import marcel.i18n.{Arg, Message}
      Message(app.Copy.greeting, ("name", Arg.from(app.TranslatedFixture.statusLabel)))
    """)
    assert(converted.contains("Message(...) passes translated text as {name}"), converted)

  test("weekday and month names and an error's English rendering are translated text"):
    List(
      compileErrors("""
        import marcel.i18n.{Locale, LocaleFormat, Message}
        val ptBr = LocaleFormat.of(Locale.PtBr)
        Message(app.Copy.greeting, "name" -> ptBr.weekday(java.time.DayOfWeek.MONDAY))
      """),
      compileErrors("""
        import marcel.i18n.{Locale, LocaleFormat, Message}
        val ptBr = LocaleFormat.of(Locale.PtBr)
        Message(app.Copy.greeting, "name" -> ptBr.monthShort(java.time.Month.MAY))
      """),
      compileErrors("""
        import marcel.i18n.{Locale, LocaleFormat, Message}
        val ptBr = LocaleFormat.of(Locale.PtBr)
        Message(app.Copy.greeting, "name" -> ptBr.monthNames.head)
      """),
      compileErrors("""
        import marcel.core.OperationError
        import marcel.i18n.Message
        val error = OperationError.Form("X", app.Copy.boom)
        Message(app.Copy.greeting, "name" -> OperationError.sourceText(error))
      """)
    ).foreach(errors => assert(errors.contains("passes translated text as {name}"), errors))

  test("text computed from translated text is refused, in a placeholder and in Arg.Text"):
    List(
      compileErrors("""
        import marcel.i18n.Message
        import app.TranslatedFixture.{labelOf, statusLabel}
        Message(app.Copy.greeting, "name" -> statusLabel.toLowerCase)
      """),
      compileErrors("""
        import marcel.i18n.Message
        import app.TranslatedFixture.{labelOf, statusLabel}
        Message(app.Copy.greeting, "name" -> s"(${statusLabel})")
      """),
      compileErrors("""
        import marcel.i18n.Message
        import app.TranslatedFixture.{labelOf, statusLabel}
        Message(app.Copy.greeting, "name" -> (statusLabel + " " + statusLabel))
      """),
      compileErrors("""
        import marcel.i18n.Message
        import app.TranslatedFixture.{labelOf, statusLabel}
        Message(app.Copy.greeting, "name" -> List(app.FixtureStatus.Pending).map(labelOf).mkString(", "))
      """)
    ).foreach(errors => assert(errors.contains("passes translated text as {name}"), errors))
    List(
      compileErrors("""
        import marcel.i18n.Arg
        import app.TranslatedFixture.{labelOf, statusLabel}
        Arg.Text(statusLabel.toLowerCase)
      """),
      compileErrors("""
        import marcel.i18n.Arg
        import app.TranslatedFixture.{labelOf, statusLabel}
        Arg.Text(s"(${statusLabel})")
      """),
      compileErrors("""
        import marcel.i18n.Arg
        import app.TranslatedFixture.{labelOf, statusLabel}
        Arg.Text(statusLabel + " " + statusLabel)
      """),
      compileErrors("""
        import marcel.i18n.Arg
        import app.TranslatedFixture.{labelOf, statusLabel}
        Arg.Text(List(app.FixtureStatus.Pending).map(labelOf).mkString(", "))
      """)
    ).foreach(errors => assert(errors.contains("Arg.Text(...) receives translated text"), errors))

  test("translated text captured in an Arg before the call is refused"):
    val capturedText = compileErrors("""
      import marcel.i18n.{Arg, Message}
      val argument = Arg.Text(app.TranslatedFixture.statusLabel)
      Message(app.Copy.greeting, "name" -> argument)
    """)
    assert(capturedText.contains("Arg.Text(...) receives translated text"), capturedText)
    val capturedFrom = compileErrors("""
      import marcel.i18n.{Arg, Message}
      val argument = Arg.from(app.TranslatedFixture.statusLabel)
      Message(app.Copy.greeting, "name" -> argument)
    """)
    assert(capturedFrom.contains("Arg.from(...) receives translated text"), capturedFrom)
    val constructed = compileErrors("""
      import marcel.i18n.Arg
      new Arg.Text(app.TranslatedFixture.statusLabel)
    """)
    assert(constructed.contains("private constructor Text"), constructed)
    val copied = compileErrors("""
      import marcel.i18n.Arg
      Arg.Text("data").copy(value = app.TranslatedFixture.statusLabel)
    """)
    assert(copied.contains("method copy cannot be accessed"), copied)

  test("a value declared as String is data, even when it holds translated text"):
    val errors = compileErrors("""
      import marcel.i18n.{Message, Messages}
      val label: String = Messages.source(app.Copy.signIn)
      def statusLabel: String = app.TranslatedFixture.statusLabel
      Message(app.Copy.greeting, "name" -> label)
      Message(app.Copy.greeting, "name" -> statusLabel)
    """)
    assertEquals(errors, "")

  test("every checked call refuses translated text: render, plural and args"):
    val rendered = compileErrors("""
      import marcel.i18n.Messages
      Messages.source(app.Copy.greeting, "name" -> app.TranslatedFixture.statusLabel)
    """)
    assert(rendered.contains("Message(...) passes translated text as {name}"), rendered)
    val plural = compileErrors("""
      import marcel.i18n.Message
      Message.plural(2L, app.Copy.bookingsAt, "where" -> app.TranslatedFixture.statusLabel)
    """)
    assert(plural.contains("Message.plural(...) passes translated text as {where}"), plural)
    val captured = compileErrors("""
      import marcel.i18n.args
      app.Copy.atMostGuests.args("max" -> app.TranslatedFixture.statusLabel)
    """)
    assert(captured.contains("args(...) passes translated text as {max}"), captured)

  test("data that is plain text still compiles"):
    val errors = compileErrors("""
      import marcel.i18n.{Arg, Message}
      val cityName: String = "Recife"
      Message(app.Copy.greeting, "name" -> cityName)
      Message(app.Copy.greeting, "name" -> Arg.Text(cityName))
      Message(app.Copy.atMostGuests, "max" -> app.TranslatedFixture.statusLabel.length)
      Message(app.Copy.greeting, "name" -> s"$cityName (${cityName.length})")
      Arg.Text(cityName.toUpperCase)
    """)
    assertEquals(errors, "")

  test("args(...) is checked against the definition it is captured from"):
    val errors = compileErrors("""
      import marcel.i18n.args
      app.Copy.atMostGuests.args("min" -> 10)
    """)
    assert(errors.contains("{max}"), errors)

  test("CopyCatalog.complete belongs to app.Copy and nowhere else"):
    val errors = compileErrors("""
      import marcel.i18n.CopyCatalog
      case class Schema()
      object NotCopy:
        val definitions = CopyCatalog.complete[Schema]()
    """)
    assert(errors.contains("app.Copy"), errors)

  /** The hole this closes: with `copy(...)` legal anywhere, `t(copy("Sign in"))` in a page
    * compiles, `app.Copy.definitions` does not carry it, `marcel i18n` never offers it to a
    * translator, and the page renders English in every locale — while the app's manifest still
    * claims to be its whole translatable surface.
    */
  test("copy(...) outside a manifest is a compile error naming where it belongs"):
    val errors = compileErrors("""
      import marcel.i18n.copy
      object Page:
        def title = copy("Sign in")
    """)
    assert(errors.contains("may only be declared in `app.Copy`"), errors)

  test("a sentence declared inline at a use site is refused the same way"):
    val errors = compileErrors("""
      import marcel.i18n.{Message, copy}
      Message(copy("Sign in"))
    """)
    assert(errors.contains("may only be declared in `app.Copy`"), errors)

  test("plural(...) outside a manifest is a compile error"):
    val errors = compileErrors("""
      import marcel.i18n.plural
      object Page:
        def count = plural(one = "{n} booking", other = "{n} bookings")
    """)
    assert(errors.contains("may only be declared in `app.Copy`"), errors)

  test("withLabels(...) outside a manifest is a compile error"):
    val errors = compileErrors("""
      import marcel.i18n.{EnumCopy, enumCopy, withLabels}
      enum Currency:
        case BRL, USD
      object Page:
        def labels = enumCopy[Currency].withLabels(Currency.BRL -> "Brazilian real")
    """)
    assert(errors.contains("may only be declared in `app.Copy`"), errors)

  test("no i18n macro source names a filesystem API"):
    // The property the whole design turns on: a compile that produced no diagnostics has changed
    // nothing in the workspace. A `java.nio.file` import in one of these files would silently make
    // compilation a writer again, which is exactly what this refactor removed.
    val sources = List(
      "framework/shared/i18n/CopyMacro.scala",
      "framework/shared/i18n/copyApi.scala",
      "framework/shared/i18n/copy.scala",
      "framework/js/i18n/ClientI18nMacro.scala"
    ).map(Path.of(_)).filter(Files.isRegularFile(_))
    assume(sources.nonEmpty, "not running from the repository root")
    val offenders = sources.filter { path =>
      val body = Files.readString(path)
      body.contains("java.nio.file") || body.contains("java.io.File") ||
      body.contains("Files.") || body.contains("FileChannel")
    }
    assertEquals(offenders.map(_.toString), Nil, s"filesystem API in an i18n macro: $offenders")
