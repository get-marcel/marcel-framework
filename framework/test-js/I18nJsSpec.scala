package marcel.i18n

import marcel.ui.{CalendarLocale, Select}
import marcel.runtime.{AppBasePath, AppServedPath}
import marcel.core.EnumName
import marcel.entity.StoredFileRef
import marcel.routes.NativePage
import munit.FunSuite
import tyrian.render

/** The browser-side surface: the installed-catalog global and the `t` / `tn` / `fmt` entry points
  * every view goes through.
  *
  * Every test restores `Messages.source` afterwards — the installed catalog is process-global by
  * design, so leaving one installed would leak into the rest of the JS suite.
  */
class I18nJsSpec extends FunSuite:

  // `copy(...)` expands only inside `app.Copy`, so the definitions live there.
  import app.{Copy, JsBookingStatus}
  import Copy.given

  private val ptBr = Messages.of(
    Locale.PtBr,
    Catalog(
      Locale.PtBr,
      Map(
        "Save" -> CatalogEntry.Text("Salvar"),
        "Hello, {name}!" -> CatalogEntry.Text("Olá, {name}!"),
        "Review: {period}" -> CatalogEntry.Text("Revisão: {period}"),
        "Review {subject} in {period}" -> CatalogEntry.Text("Revisão de {subject} em {period}"),
        "{n} booking" -> CatalogEntry.Plural("{n} agendamento", "{n} agendamentos", None)
      ),
      Map(EnumName("JsBookingStatus") -> Map("Confirmed" -> "Confirmado"))
    )
  )

  override def beforeEach(context: BeforeEach): Unit = I18n.installSource(Copy.definitions)

  override def afterEach(context: AfterEach): Unit =
    I18n.installSource(CopyCatalog.empty)
    I18n.install(Messages.source)

  test("nothing installed renders the English source"):
    assertEquals(currentLocale, Locale.En)
    assertEquals(t(Copy.save), "Save")

  test("install swaps the catalog for every entry point"):
    I18n.install(ptBr)
    assertEquals(currentLocale, Locale.PtBr)
    assertEquals(t(Copy.save), "Salvar")
    assertEquals(t(Copy.greeting, "name" -> "Ana"), "Olá, Ana!")
    assertEquals(tn(2, Copy.bookingCount), "2 agendamentos")
    assertEquals(fmt.money(123450, "BRL"), "R$ 1.234,50")

  test("a typed copy call renders through the catalog installed when it runs"):
    val november = java.time.YearMonth.of(2026, 11)
    def reviewLabel = Copy.reviewMonth(november)
    assertEquals(reviewLabel, "Review: November 2026")
    I18n.install(ptBr)
    assertEquals(reviewLabel, "Revisão: novembro de 2026")
    assertEquals(
      Copy.subjectReview("Ana", Arg(november, DateFormat.ShortMonthYear)),
      "Revisão de Ana em nov de 2026"
    )
    assertEquals(
      t(Copy.subjectReview.message("Ana", november)),
      "Revisão de Ana em novembro de 2026"
    )

  test("a key the catalog lacks falls back to the source"):
    I18n.install(ptBr)
    assertEquals(t(Copy.cancel), "Cancel")
    assertEquals(tn(3, Copy.tableCount), "3 tables")

  test("an eager typed copy call is a compile error"):
    val errors = compileErrors("""
      object Page:
        val heading = Copy.reviewMonth(java.time.YearMonth.of(2026, 11))
    """)
    assert(errors.contains("'heading' is evaluated when its owner is constructed"), errors)

  test("t renders a Message value"):
    I18n.install(ptBr)
    assertEquals(
      t(TestMessages.text("Hello, {name}!", "name" -> "Ana")),
      "Olá, Ana!"
    )

  test("t translates an enum value through EnumCopy"):
    I18n.install(ptBr)
    assertEquals(t(JsBookingStatus.Confirmed), "Confirmado")
    assertEquals(t(JsBookingStatus.AwaitingPayment), "Awaiting payment")

  test("t and tn refuse translated text as an argument, however it arrives"):
    val enumLabel = compileErrors("""
      object Page:
        def view = t(Copy.greeting, "name" -> t(JsBookingStatus.Confirmed))
    """)
    assert(enumLabel.contains("t(...) passes translated text as {name}"), enumLabel)
    val plural = compileErrors("""
      object Page:
        def view =
          val label = t(Copy.save)
          tn(2, Copy.bookingsAt, "where" -> label)
    """)
    assert(plural.contains("tn(...) passes translated text as {where}"), plural)
    val viaVal = compileErrors("""
      object Page:
        def view =
          val label = t(Copy.save)
          t(Copy.greeting, "name" -> label)
    """)
    assert(viaVal.contains("t(...) passes translated text as {name}"), viaVal)

  test("t still takes plain text as data"):
    val errors = compileErrors("""
      object Page:
        def view(customerName: String) = t(Copy.greeting, "name" -> customerName)
    """)
    assertEquals(errors, "")

  test("fmt follows the installed locale"):
    assertEquals(fmt.count(1234), "1,234")
    I18n.install(ptBr)
    assertEquals(fmt.count(1234), "1.234")

  test("the app base path is the path of the document's base"):
    assertEquals(AppBasePath.fromBaseUri("https://shop.getmarcel.app/"), "/")
    assertEquals(AppBasePath.fromBaseUri("http://marcel.localhost:8081/apps/aaa/"), "/apps/aaa/")

  test("a page path is the document path below the app base"):
    assertEquals(AppBasePath.pagePath("/", "/"), Some(""))
    assertEquals(AppBasePath.pagePath("/apps/aaa/orders/1", "/apps/aaa/"), Some("orders/1"))
    assertEquals(AppBasePath.pagePath("/apps/aaa", "/apps/aaa/"), Some(""))
    assertEquals(AppBasePath.pagePath("/apps/shop/orders/1", "/"), Some("apps/shop/orders/1"))
    assertEquals(AppBasePath.pagePath("/apps/bbb/orders/1", "/apps/aaa/"), None)

  test("app-served paths resolve below root and fleet app paths"):
    val people = AppServedPath.of(NativePage.People)
    assertEquals(AppBasePath.appServedUrl(people, "/"), "/auth/people")
    assertEquals(AppBasePath.appServedUrl(people, "/apps/aaa/"), "/apps/aaa/auth/people")
    assertEquals(
      AppBasePath.appServedUrl(
        AppServedPath.ofFile(StoredFileRef.fromKey("receipts/a b.pdf").fold(fail(_), identity)),
        "/apps/aaa/"
      ),
      "/apps/aaa/__marcel/files/content/receipts/a%20b.pdf"
    )

  test("a placeholder with no matching argument is left literal"):
    // Only reachable through a runtime-built message: `t(definition, args*)` rejects an argument
    // mismatch at compile time (`CopyMacroSpec`).
    I18n.install(ptBr)
    assertEquals(
      t(TestMessages.text("Hello, {name}!", "other" -> "Ana")),
      "Olá, {name}!"
    )

  test("tn injects the count into both forms"):
    I18n.install(ptBr)
    assertEquals(tn(1, Copy.bookingCount), "1 agendamento")
    assertEquals(tn(0, Copy.bookingCount), "0 agendamentos")

  test("fmt.date follows the installed locale"):
    assertEquals(fmt.date(java.time.LocalDate.of(2026, 8, 20)), "Aug 20, 2026")
    I18n.install(ptBr)
    assertEquals(fmt.date(java.time.LocalDate.of(2026, 8, 20)), "20/08/2026")

  test("I18n.current is the source renderer until the shell installs one"):
    assertEquals(I18n.current.locale, Locale.En)
    I18n.install(ptBr)
    assertEquals(I18n.current.locale, Locale.PtBr)
    assertEquals(I18n.current.catalog.messages.get("Save"), Some(CatalogEntry.Text("Salvar")))

  test("CalendarLocale.current reads the installed locale's calendar names"):
    // `Calendar` and `DatePicker` default to this, so a locale switch has to move them.
    assertEquals(CalendarLocale.current.monthNames.head, "January")
    I18n.install(ptBr)
    assertEquals(CalendarLocale.current.monthNames.head, "Janeiro")
    assertEquals(
      CalendarLocale.current.weekdayNames,
      List("Seg", "Ter", "Qua", "Qui", "Sex", "Sáb", "Dom")
    )

  test("Select.forEnum labels its options through the installed catalog"):
    I18n.install(ptBr)
    val out = render(
      Select.forEnum[Unit, JsBookingStatus](
        state = Right(Some(JsBookingStatus.Pending)),
        elemId = "status",
        onChange = _ => ()
      )
    )
    // Values stay the wire case names; only the labels are translated.
    assert(out.contains("value=\"Confirmed\""), out)
    assert(out.contains("Confirmado"), out)
    assert(!out.contains(">Confirmed<"), out)
    // A case the catalog has no entry for falls back to the humanised English label.
    assert(out.contains("Awaiting payment"), out)
