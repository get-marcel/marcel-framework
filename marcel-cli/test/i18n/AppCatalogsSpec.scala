package marcel.cli.i18n

import cats.data.NonEmptyList
import marcel.cli.report.*
import marcel.cli.workspace.*
import marcel.core.EnumName
import marcel.i18n.*
import munit.FunSuite

import java.nio.file.Files

class AppCatalogsSpec extends FunSuite:

  private val path = WorkspaceLayout.appCatalogFile(Locale.PtBr)
  private val status = EnumName("BookingStatus")

  private val signIn = CopyEntry.Text("signIn", "Sign in", None, Nil)
  private val greeting = CopyEntry.Text("greeting", "Hello, {name}!", None, List("name"))
  private val openVerb = CopyEntry.Text("openAction", "Open", Some("verb"), Nil)
  private val bookings = plural("{n} bookings")
  private val statuses = statusEnum("Pending" -> "Pending", "Confirmed" -> "Confirmed")

  private def plural(other: String) =
    CopyEntry.Plural("bookingCount", "{n} booking", other, None, Nil)

  private def statusEnum(cases: (String, String)*) =
    CopyEntry.Enum("status", status, cases.toList.map(EnumCaseCopy(_, _)))

  private def copyOf(entries: CopyEntry*): AppCopy = shownIn(Locale.PtBr)(entries*)

  private def shownIn(locales: Locale*)(entries: CopyEntry*): AppCopy =
    AppCopy(
      NonEmptyList.fromListUnsafe(locales.toList),
      CopyCatalog
        .of(entries.toList)
        .fold(problems => fail(problems.map(_.render).mkString("; ")), identity)
    )

  private def workspace(catalog: Option[String] = None): WorkspaceLayout =
    val created = WorkspaceLayout(Files.createTempDirectory("marcel-app-catalogs"))
    catalog.foreach(created.write(path, _))
    created

  private def workspaceWith(
      messages: Map[String, CatalogEntry],
      enums: Map[EnumName, Map[String, String]] = Map.empty
  ): WorkspaceLayout =
    val catalog = Catalog(Locale.PtBr, messages, enums)
    workspace(Some(CatalogFile(catalog, SourceTexts.empty).render))

  private def fileOf(workspace: WorkspaceLayout): CatalogFile =
    CatalogFile
      .parse(workspace.read(path).getOrElse(fail("the catalog was not written")))
      .fold(failure => fail(failure.render), identity)

  private def edit(workspace: WorkspaceLayout)(change: Catalog => Catalog): Unit =
    val file = fileOf(workspace)
    workspace.write(path, file.copy(catalog = change(file.catalog)).render)

  private def codes(issues: List[Diagnostic]): List[(DiagnosticCode, Severity)] =
    issues.map(issue => issue.code -> issue.severity)

  private val missing = I18nCode.I18nMissing -> Severity.Error
  private val pending = I18nCode.I18nPending -> Severity.Error

  test("an absent file reports every text once, by its English and its name in Copy") {
    val issues = AppCatalogs.check(workspace(), copyOf(signIn, bookings))
    assertEquals(codes(issues), List.fill(2)(missing))
    assertEquals(issues.map(_.path).distinct, List(path))
    assert(issues.head.message.contains("Sign in"), issues.head.message)
    assert(issues.head.message.contains("Copy.signIn"), issues.head.message)
  }

  test("a finding shows the English that its key leaves out") {
    val messages = AppCatalogs
      .check(workspace(), copyOf(bookings, statusEnum("Pending" -> "Waiting for you")))
      .map(_.message)
    assert(messages.head.contains("{n} bookings"), messages.head)
    assert(messages.last.contains("Waiting for you"), messages.last)
  }

  test("an app needs a file only for the languages it declares besides English") {
    assertEquals(AppCatalogs.check(workspace(), shownIn(Locale.En)(signIn)), Nil)
    assertEquals(AppCatalogs.sync(workspace(), shownIn(Locale.En)(signIn)), Nil)
    val both = AppCatalogs.check(workspace(), shownIn(Locale.En, Locale.PtBr)(signIn))
    assertEquals(codes(both), List(missing))
  }

  test("an app that says nothing needs no file and gets none") {
    val empty = workspace()
    assertEquals(AppCatalogs.check(empty, copyOf()), Nil)
    assertEquals(AppCatalogs.sync(empty, copyOf()), Nil)
    assertEquals(empty.read(path), None)
  }

  test("null, blank and half-written translations are untranslated, which is an error") {
    val app = workspaceWith(
      Map(
        "Sign in" -> CatalogEntry.Pending,
        "Hello, {name}!" -> CatalogEntry.Text("  "),
        "{n} booking" -> CatalogEntry.Plural("{n} reserva", "", None)
      ),
      Map(status -> Map("Pending" -> "", "Confirmed" -> "Confirmada"))
    )
    val issues = AppCatalogs.check(app, copyOf(signIn, greeting, bookings, statuses))
    assertEquals(codes(issues), List.fill(4)(pending))
  }

  test("other placeholders and another shape are errors") {
    val app = workspaceWith(
      Map(
        "Hello, {name}!" -> CatalogEntry.Text("Olá, {nome}!"),
        "{n} booking" -> CatalogEntry.Text("reserva"),
        "Sign in" -> CatalogEntry.Plural("Entrar", "Entrar", None)
      )
    )
    assertEquals(
      codes(AppCatalogs.check(app, copyOf(greeting, bookings, signIn))),
      List(
        I18nCode.I18nPlaceholderMismatch -> Severity.Error,
        I18nCode.I18nShapeMismatch -> Severity.Error,
        I18nCode.I18nShapeMismatch -> Severity.Error
      )
    )
  }

  test("a translation that nothing uses is only a warning") {
    val app = workspaceWith(
      Map("Sign in" -> CatalogEntry.Text("Entrar"), "Gone" -> CatalogEntry.Text("Sumiu"))
    )
    val issues = AppCatalogs.check(app, copyOf(signIn))
    assertEquals(codes(issues), List(I18nCode.I18nOrphan -> Severity.Warning))
  }

  test("a text with a context is found under its own key") {
    val app = workspaceWith(Map("verb|Open" -> CatalogEntry.Text("Abrir")))
    assertEquals(AppCatalogs.check(app, copyOf(openVerb)), Nil)
  }

  test("sync writes an empty entry of the right shape for each text, and a second run nothing") {
    val app = workspace()
    val copy = copyOf(signIn, bookings, statuses)
    val changes = AppCatalogs.sync(app, copy)
    assertEquals(changes, List(FileChange(path, FileChangeKind.I18nCreated)))
    assertEquals(
      fileOf(app).catalog,
      Catalog(
        Locale.PtBr,
        Map("Sign in" -> CatalogEntry.Pending, "{n} booking" -> CatalogEntry.PendingPlural),
        Map(status -> Map("Pending" -> "", "Confirmed" -> ""))
      )
    )
    assertEquals(codes(AppCatalogs.check(app, copy)), List.fill(4)(pending))
    assertEquals(AppCatalogs.sync(app, copy), Nil)
  }

  test("filling in what sync wrote completes the app, and sync keeps it to the letter") {
    val app = workspace()
    val source = "🏆 Café winner — Loading… 🎉"
    val copy = copyOf(CopyEntry.Text("winner", source, None, Nil), bookings, statuses)
    AppCatalogs.sync(app, copy): Unit
    val messages = Map(
      source -> CatalogEntry.Text("🏆 Campeão — Carregando… 🎉"),
      "{n} booking" -> CatalogEntry.Plural("{n} reserva", "{n} reservas", Some("Nenhuma"))
    )
    val enums = Map(status -> Map("Pending" -> "Pendente", "Confirmed" -> "Confirmada"))
    edit(app)(_.copy(messages = messages, enums = enums))
    assertEquals(AppCatalogs.check(app, copy), Nil)
    AppCatalogs.sync(app, copy): Unit
    assertEquals(fileOf(app).catalog, Catalog(Locale.PtBr, messages, enums))
  }

  test("a new plural form or label asks for its translation again, and only that one") {
    val app = workspace()
    AppCatalogs.sync(app, copyOf(bookings, statuses)): Unit
    edit(app)(
      _.copy(
        messages = Map("{n} booking" -> CatalogEntry.Plural("{n} reserva", "{n} reservas", None)),
        enums = Map(status -> Map("Pending" -> "Pendente", "Confirmed" -> "Confirmada"))
      )
    )
    val reworded = copyOf(
      plural("{n} bookings so far"),
      statusEnum("Pending" -> "Waiting for you", "Confirmed" -> "Confirmed")
    )

    val stale = AppCatalogs.check(app, reworded)
    assertEquals(codes(stale), List.fill(2)(I18nCode.I18nStale -> Severity.Error))
    assert(stale.last.message.contains("Waiting for you"), stale.last.message)
    assert(stale.forall(_.hint.exists(_.contains("empties this entry"))), stale)

    AppCatalogs.sync(app, reworded): Unit
    val catalog = fileOf(app).catalog
    assertEquals(catalog.messages, Map("{n} booking" -> CatalogEntry.PendingPlural))
    assertEquals(catalog.enums, Map(status -> Map("Pending" -> "", "Confirmed" -> "Confirmada")))
    assertEquals(codes(AppCatalogs.check(app, reworded)), List.fill(2)(pending))
  }

  test("a file from before the English was recorded keeps its translations") {
    val app = workspaceWith(
      Map("{n} booking" -> CatalogEntry.Plural("{n} reserva", "{n} reservas", None)),
      Map(status -> Map("Pending" -> "Pendente", "Confirmed" -> "Confirmada"))
    )
    val before = fileOf(app).catalog
    val copy = copyOf(bookings, statuses)
    assertEquals(AppCatalogs.check(app, copy), Nil)
    AppCatalogs.sync(app, copy): Unit
    assertEquals(fileOf(app), CatalogFile(before, SourceTexts.of(copy.definitions)))
  }

  test("sync drops what nothing uses and replaces an entry of another shape") {
    val app = workspaceWith(
      Map("Rare" -> CatalogEntry.Text("Raro"), "{n} booking" -> CatalogEntry.Text("reserva")),
      Map(EnumName("Gone") -> Map("A" -> "B"))
    )
    AppCatalogs.sync(app, copyOf(bookings)): Unit
    assertEquals(
      fileOf(app).catalog,
      Catalog(Locale.PtBr, Map("{n} booking" -> CatalogEntry.PendingPlural), Map.empty)
    )
  }

  test("sync keeps a translation with wrong placeholders, for its writer to correct") {
    val wrong = Map("Hello, {name}!" -> CatalogEntry.Text("Olá, {nome}!"))
    val app = workspaceWith(wrong)
    AppCatalogs.sync(app, copyOf(greeting)): Unit
    assertEquals(fileOf(app).catalog.messages, wrong)
  }

  test("sync drops a blank zero form and keeps the plural's other forms") {
    val app = workspaceWith(
      Map("{n} booking" -> CatalogEntry.Plural("{n} reserva", "{n} reservas", Some(" ")))
    )
    AppCatalogs.sync(app, copyOf(bookings)): Unit
    assertEquals(
      fileOf(app).catalog.messages,
      Map("{n} booking" -> CatalogEntry.Plural("{n} reserva", "{n} reservas", None))
    )
  }

  test("a renamed field with the same English keeps its translation") {
    val app = workspaceWith(Map("Sign in" -> CatalogEntry.Text("Entrar")))
    AppCatalogs.sync(app, copyOf(CopyEntry.Text("enter", "Sign in", None, Nil))): Unit
    assertEquals(fileOf(app).catalog.messages, Map("Sign in" -> CatalogEntry.Text("Entrar")))
  }

  test("a file that does not decode is one finding, and sync leaves it as it is") {
    List("{ not json", """{"locale":"en"}""", """{"locale":"pt-BR","mesages":{}}""").foreach {
      raw =>
        val app = workspace(Some(raw))
        assertEquals(AppCatalogs.sync(app, copyOf(signIn, bookings)), Nil, raw)
        assertEquals(app.read(path), Some(raw))
        assertEquals(
          codes(AppCatalogs.check(app, copyOf(signIn, bookings))),
          List(I18nCode.I18nFileInvalid -> Severity.Error),
          raw
        )
    }
  }

  test("a file that is not UTF-8 is a finding instead of a crash") {
    val app = workspace(Some(""))
    Files.write(app.resolve(path), Array[Byte](0x7b, 0xc3.toByte)): Unit
    AppCatalogs.load(app, Locale.PtBr) match
      case FileStatus.Invalid(issue) =>
        assertEquals(issue.code, I18nCode.I18nFileInvalid)
        assert(issue.message.contains("could not be read"), issue.message)
      case other => fail(s"expected Invalid, got $other")
  }

  test("an auth page that names a text the app lacks is reported, also after a sync") {
    val app = workspace()
    app.write("web/auth-login.html", "<h1>{{copy:app.missing}}</h1>")
    val report = I18nEngine.runApp(app, I18nMode.Sync, copyOf(signIn))
    assertEquals(report.status, ReportStatus.Changed)
    assertEquals(report.exitCode, 2)
    assert(report.issues.exists(_.code == I18nCode.I18nAuthCopyUnknown), report.issues)
  }

  test("check writes nothing, and a complete app exits with 0") {
    val untranslated = workspace()
    val report = I18nEngine.runApp(untranslated, I18nMode.Check, copyOf(signIn))
    assertEquals((report.exitCode, report.changes), (2, Nil))
    assertEquals(untranslated.read(path), None)
    val complete = workspaceWith(Map("Sign in" -> CatalogEntry.Text("Entrar")))
    assertEquals(I18nEngine.runApp(complete, I18nMode.Check, copyOf(signIn)).exitCode, 0)
  }
