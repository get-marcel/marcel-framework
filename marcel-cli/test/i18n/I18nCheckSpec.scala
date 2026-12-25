package marcel.cli.i18n

import marcel.cli.report.*
import marcel.cli.workspace.*
import marcel.core.EnumName
import marcel.i18n.{Catalog, CatalogEntry, CopyCatalog, CopyEntry, EnumCaseCopy, Locale}
import munit.FunSuite

/** Covers pure comparison for i18n check and sync. */
class I18nCheckSpec extends FunSuite:

  private val locale = Locale.PtBr
  private val catalogPath = WorkspaceLayout.appCatalogFile(locale)
  private val contractTranslationPath = WorkspaceLayout.appContractTranslationFile(locale)

  private def manifest(entries: CopyEntry*): CopySource =
    CopySource.App(
      CopyCatalog.of(entries.toList).getOrElse(fail("the fixture manifest must be valid"))
    )

  private val signIn = CopyEntry.Text("signIn", "Sign in", None, Nil)
  private val greeting = CopyEntry.Text("greeting", "Hello, {name}!", None, List("name"))
  private val bookingCount =
    CopyEntry.Plural("bookingCount", "{n} booking", "{n} bookings", None, Nil)
  private val statusEnum = CopyEntry.Enum(
    "status",
    EnumName("BookingStatus"),
    List(EnumCaseCopy("Pending", "Pending"), EnumCaseCopy("Confirmed", "Confirmed"))
  )

  private def filesOf(
      messages: Map[String, CatalogEntry] = Map.empty,
      enums: Map[EnumName, Map[String, String]] = Map.empty,
      contractTranslation: ContractTranslationStatus = ContractTranslationStatus.Absent
  ): LocaleFiles =
    LocaleFiles(
      locale,
      FileStatus.Loaded(Catalog(locale, messages, enums)),
      contractTranslation,
      contractTranslationPath
    )

  private def codesOf(issues: List[Diagnostic]): List[(DiagnosticCode, Severity)] =
    issues.map(issue => issue.code -> issue.severity)

  test("a definition the file does not carry is MISSING, and an error") {
    val issues = I18nCheck.compare(Nil, filesOf(), manifest(signIn))
    assertEquals(codesOf(issues), List(I18nCode.I18nMissing -> Severity.Error))
    assert(issues.head.message.contains("Sign in"), clues(issues.head.message))
    assert(issues.head.message.contains("Copy.signIn"), clues(issues.head.message))
    assertEquals(issues.head.path, catalogPath)
  }

  test("an absent catalog file reports every definition, once each") {
    val issues = I18nCheck.compare(
      Nil,
      LocaleFiles(
        locale,
        FileStatus.Absent,
        ContractTranslationStatus.Absent,
        contractTranslationPath
      ),
      manifest(signIn, bookingCount)
    )
    assertEquals(codesOf(issues), List.fill(2)(I18nCode.I18nMissing -> Severity.Error))
  }

  test("an app that says nothing needs no catalog file at all") {
    val issues =
      I18nCheck.compare(
        Nil,
        LocaleFiles(
          locale,
          FileStatus.Absent,
          ContractTranslationStatus.Absent,
          contractTranslationPath
        ),
        manifest()
      )
    assertEquals(issues, Nil)
  }

  test("a key carried as null is pending, and a translated one is silent") {
    val issues = I18nCheck.compare(
      Nil,
      filesOf(messages =
        Map(
          "Sign in" -> CatalogEntry.Pending,
          "Hello, {name}!" -> CatalogEntry.Text("Olá, {name}!")
        )
      ),
      manifest(signIn, greeting)
    )
    assertEquals(codesOf(issues), List(I18nCode.I18nPending -> Severity.Warning))
    assert(issues.head.message.contains("Sign in"), clues(issues.head.message))
  }

  test("a plural scaffolded with no forms is pending, not a shape defect") {
    val issues = I18nCheck.compare(
      Nil,
      filesOf(messages = Map("{n} booking" -> CatalogEntry.PendingPlural)),
      manifest(bookingCount)
    )
    assertEquals(codesOf(issues), List(I18nCode.I18nPending -> Severity.Warning))
  }

  test("a blank translation is pending too") {
    val issues = I18nCheck.compare(
      Nil,
      filesOf(messages = Map("Sign in" -> CatalogEntry.Text("   "))),
      manifest(signIn)
    )
    assertEquals(codesOf(issues), List(I18nCode.I18nPending -> Severity.Warning))
  }

  test("a translation whose placeholders contradict the DEFINITION is an error") {
    val issues = I18nCheck.compare(
      Nil,
      filesOf(messages = Map("Hello, {name}!" -> CatalogEntry.Text("Olá, {nome}!"))),
      manifest(greeting)
    )
    assertEquals(codesOf(issues), List(I18nCode.I18nPlaceholderMismatch -> Severity.Error))
    assert(issues.head.message.contains("{nome}"), clues(issues.head.message))
  }

  test("a plural translated as a single value is a shape mismatch, and the reverse") {
    val asText = I18nCheck.compare(
      Nil,
      filesOf(messages = Map("{n} booking" -> CatalogEntry.Text("agendamento"))),
      manifest(bookingCount)
    )
    assertEquals(codesOf(asText), List(I18nCode.I18nShapeMismatch -> Severity.Error))
    val asPlural = I18nCheck.compare(
      Nil,
      filesOf(messages = Map("Sign in" -> CatalogEntry.Plural("Entrar", "Entrar", None))),
      manifest(signIn)
    )
    assertEquals(codesOf(asPlural), List(I18nCode.I18nShapeMismatch -> Severity.Error))
  }

  test("a value no definition asks for is an ORPHAN, and only a warning") {
    val issues = I18nCheck.compare(
      Nil,
      filesOf(messages =
        Map("Sign in" -> CatalogEntry.Text("Entrar"), "Gone" -> CatalogEntry.Text("Sumiu"))
      ),
      manifest(signIn)
    )
    assertEquals(codesOf(issues), List(I18nCode.I18nOrphan -> Severity.Warning))
    assert(issues.head.message.contains("Gone"), clues(issues.head.message))
  }

  test("an enum is judged case by case, section and all") {
    val issues = I18nCheck.compare(
      Nil,
      filesOf(enums =
        Map(EnumName("BookingStatus") -> Map("Pending" -> "Pendente", "Gone" -> "Sumiu"))
      ),
      manifest(statusEnum)
    )
    assertEquals(
      codesOf(issues).toSet,
      Set[(DiagnosticCode, Severity)](
        I18nCode.I18nMissing -> Severity.Error,
        I18nCode.I18nOrphan -> Severity.Warning
      )
    )
    assert(
      issues.exists(_.message.contains("enums.BookingStatus.Confirmed")),
      clues(issues.map(_.message))
    )
  }

  test("a blank enum label is pending, not missing") {
    val issues = I18nCheck.compare(
      Nil,
      filesOf(enums =
        Map(EnumName("BookingStatus") -> Map("Pending" -> "", "Confirmed" -> "Confirmado"))
      ),
      manifest(statusEnum)
    )
    assertEquals(codesOf(issues), List(I18nCode.I18nPending -> Severity.Warning))
  }

  test("a context-keyed definition is looked up under its prefixed key") {
    val openVerb = CopyEntry.Text("openAction", "Open", Some("verb"), Nil)
    val issues = I18nCheck.compare(
      Nil,
      filesOf(messages = Map("verb|Open" -> CatalogEntry.Text("Abrir"))),
      manifest(openVerb)
    )
    assertEquals(issues, Nil)
  }

  /** Contract-only checks have no artifact catalog to compare. */
  test("contract-only mode says nothing at all about the runtime catalog") {
    val issues = I18nCheck.compare(
      Nil,
      filesOf(messages = Map("Whatever" -> CatalogEntry.Text("Seja o que for"))),
      CopySource.ContractOnly
    )
    assertEquals(issues, Nil)
  }

  test("a catalog that did not decode is one diagnostic, not one per definition") {
    val invalid = Diagnostic(I18nCode.I18nFileInvalid, catalogPath, "broken")
    val issues = I18nCheck.compare(
      Nil,
      LocaleFiles(
        locale,
        FileStatus.Invalid(invalid),
        ContractTranslationStatus.Absent,
        contractTranslationPath
      ),
      manifest(signIn, greeting, bookingCount)
    )
    assertEquals(codesOf(issues), List(I18nCode.I18nFileInvalid -> Severity.Error))
  }

  private def entryOf(path: String, english: String, isRequired: Boolean = true) =
    ContractEntry(ContractKey(path.split('.').toList), english, isRequired)

  test("no contract translation file at all is untranslated, not drift") {
    val issues = I18nCheck.compare(
      List(entryOf("entities.booking.title", "Booking")),
      filesOf(),
      manifest()
    )
    assertEquals(codesOf(issues), List(I18nCode.TranslationPending -> Severity.Warning))
    assertEquals(issues.head.path, contractTranslationPath)
  }

  test("a contract entry the translation file lacks is drift, and an error") {
    val contractEntries = List(entryOf("entities.booking.title", "Booking"))
    val contractTranslation =
      ContractTranslation(locale, List(ContractKey.of("other") -> Some("Outro")))
    val issues = I18nCheck.compare(
      contractEntries,
      filesOf(contractTranslation =
        ContractTranslationStatus.Loaded(
          contractTranslation,
          ContractTranslationAnalysis.coverage(contractEntries, contractTranslation)
        )
      ),
      manifest()
    )
    assertEquals(codesOf(issues), List(I18nCode.TranslationMissing -> Severity.Error))
  }

  test("an optional contractEntries field is never reported") {
    val issues = I18nCheck.compare(
      List(entryOf("diagrams.flow.mermaid", "graph TD", isRequired = false)),
      filesOf(),
      manifest()
    )
    assertEquals(issues, Nil)
  }
