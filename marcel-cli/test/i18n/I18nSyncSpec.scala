package marcel.cli.i18n

import cats.data.NonEmptyList
import marcel.cli.contract.ContractFixtures
import marcel.cli.contract.load.*
import marcel.cli.contract.model.*
import marcel.cli.report.*
import marcel.cli.workspace.*
import marcel.i18n.{Catalog, CatalogEntry, Locale}
import munit.FunSuite

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

class I18nSyncSpec extends FunSuite:

  private def draftText(source: String, value: Option[String]): DraftMessage =
    DraftMessage.Text(
      id = source.filter(_.isLetterOrDigit),
      english = source,
      context = None,
      placeholders = marcel.i18n.Catalog.placeholderNames(source),
      value = value
    )

  private def draftPlural(one: String, value: Option[TranslatedValue.Plural]): DraftMessage =
    DraftMessage.Plural(
      id = one.filter(_.isLetterOrDigit),
      one = one,
      other = one.replace("booking", "bookings").replace("slot", "slots"),
      context = None,
      placeholders = marcel.i18n.Catalog.placeholderNames(one).filterNot(_ == "n"),
      value = value
    )

  private def textEntry(source: String): marcel.i18n.CopyEntry =
    marcel.i18n.CopyEntry.Text(
      source.filter(_.isLetterOrDigit),
      source,
      None,
      marcel.i18n.Catalog.placeholderNames(source)
    )

  private def pluralEntry(one: String, other: String): marcel.i18n.CopyEntry =
    marcel.i18n.CopyEntry.Plural(
      one.filter(_.isLetterOrDigit),
      one,
      other,
      None,
      marcel.i18n.Catalog.placeholderNames(one).filterNot(_ == "n")
    )

  private def enumEntry(name: String, cases: (String, String)*): marcel.i18n.CopyEntry =
    marcel.i18n.CopyEntry.Enum(
      name.filter(_.isLetterOrDigit),
      marcel.core.EnumName(name),
      cases.toList.map((caseName, label) => marcel.i18n.EnumCaseCopy(caseName, label))
    )

  private def sourceOf(entries: marcel.i18n.CopyEntry*): marcel.i18n.CopyCatalog =
    marcel.i18n.CopyCatalog
      .of(entries.toList)
      .fold(problems => fail(problems.map(_.render).mkString("; ")), identity)

  private val locale = Locale.PtBr

  private def appMessageIdentity(key: String): I18nTranslationIdentity =
    I18nTranslationIdentity.App(AppTranslationIdentity.Message(key))

  private def appEnumIdentity(enumName: String, caseName: String): I18nTranslationIdentity =
    I18nTranslationIdentity.App(
      AppTranslationIdentity.EnumLabel(marcel.core.EnumName(enumName), caseName)
    )

  private def contractIdentity(segments: String*): I18nTranslationIdentity =
    I18nTranslationIdentity.Contract(ContractKey.of(segments*))

  private def freshWorkspace(catalog: Option[String] = None): WorkspaceLayout =
    val repository = Path.of(".").toAbsolutePath.normalize
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-i18n-sync"))
    val studio = workspace.resolve(WorkspaceLayout.StudioDirectory)
    Files.createDirectories(studio)
    Files.copy(
      repository.resolve("marcel-cli/test/fixtures/pending-scaffold/reference.use-cases.json"),
      workspace.appContract
    )
    Files.copy(
      repository.resolve("framework/contract/app-contract.schema.json"),
      studio.resolve("app-contract.schema.json")
    )
    Files.copy(
      repository.resolve("framework/contract/app-contract-translation.schema.json"),
      studio.resolve("app-contract-translation.schema.json")
    )
    catalog.foreach { body =>
      val file = catalogPath(workspace)
      Files.createDirectories(file.getParent)
      Files.writeString(file, body, StandardCharsets.UTF_8)
    }
    workspace

  private def catalogPath(workspace: WorkspaceLayout): Path =
    workspace.resolve(WorkspaceLayout.appCatalogFile(locale))

  private def contractTranslationPath(workspace: WorkspaceLayout): Path =
    workspace.resolve(WorkspaceLayout.appContractTranslationFile(locale))

  private def writeAuthOverride(workspace: WorkspaceLayout, fileName: String, body: String): Unit =
    val path = workspace.resolve(s"web/$fileName")
    Files.createDirectories(path.getParent)
    Files.writeString(path, body, StandardCharsets.UTF_8): Unit

  private def readContractTranslation(workspace: WorkspaceLayout): ContractTranslation =
    ContractTranslation
      .decode(Files.readString(contractTranslationPath(workspace), StandardCharsets.UTF_8))
      .fold(failure => fail(failure.render), identity)

  private def readCatalog(workspace: WorkspaceLayout): Catalog =
    io.circe.parser
      .decode[Catalog](
        Files
          .readString(catalogPath(workspace), StandardCharsets.UTF_8)
      )
      .fold(failure => fail(failure.getMessage), identity)

  private def contractOf(workspace: WorkspaceLayout): Contract =
    ContractLoader.load(workspace) match
      case Left(rejected) => fail(rejected.report.issues.mkString("\n"))
      case Right(loaded) => loaded.contract

  private def sync(
      workspace: WorkspaceLayout,
      provider: () => Either[
        TranslationFailure,
        TranslationProvider[TranslationFile, I18nTranslationIdentity]
      ]
  ): ContractReport =
    I18nEngine.run(workspace, I18nOptions(I18nMode.Translate, I18nScope.ContractOnly), provider)

  private def syncAgainst(
      workspace: WorkspaceLayout,
      source: marcel.i18n.CopyCatalog,
      provider: () => Either[
        TranslationFailure,
        TranslationProvider[TranslationFile, I18nTranslationIdentity]
      ]
  ): ContractReport =
    I18nEngine.run(
      workspace,
      I18nOptions(I18nMode.Translate, I18nScope.Full(Path.of("candidate.jar"))),
      provider,
      _ => Right(source)
    )

  private def checkAgainst(
      workspace: WorkspaceLayout,
      source: marcel.i18n.CopyCatalog
  ): ContractReport =
    I18nEngine.run(
      workspace,
      I18nOptions(I18nMode.Check, I18nScope.Full(Path.of("candidate.jar"))),
      noKey,
      _ => Right(source)
    )

  private val noKey: () => Either[
    TranslationFailure,
    TranslationProvider[TranslationFile, I18nTranslationIdentity]
  ] =
    () => Left(TranslationFailure.NotConfigured("ANTHROPIC_API_KEY is not set"))

  test("sync creates the contract translation file with every entry scaffolded as null") {
    val workspace = freshWorkspace()
    val report = sync(workspace, noKey)
    assertEquals(
      report.status,
      ReportStatus.Changed,
      clues(report.renderHuman(ReportSubject.Translations))
    )
    assert(Files.isRegularFile(contractTranslationPath(workspace)))
    val contractTranslation = readContractTranslation(workspace)
    assertEquals(contractTranslation.locale, locale)
    assert(contractTranslation.entries.nonEmpty)
    assert(
      contractTranslation.entries.forall(_._2.isEmpty),
      clues(contractTranslation.entries.filter(_._2.isDefined))
    )
    assert(contractTranslation.byPath.contains("app"))
    assert(contractTranslation.byPath.contains("entities.service.title"))
    assert(contractTranslation.byPath.contains("entities.service.fields.name.label"))
  }

  test("sync reads a legacy translation companion and writes the canonical file") {
    val workspace = freshWorkspace()
    sync(workspace, noKey): Unit
    val canonical = contractTranslationPath(workspace)
    val existing = Files.readString(canonical, StandardCharsets.UTF_8)
    val legacy = workspace.resolve(WorkspaceLayout.legacyAppContractTranslationFile(locale))
    Files.move(canonical, legacy): Unit

    val report = sync(workspace, noKey)

    assertEquals(
      report.changes.map(_.path),
      List(WorkspaceLayout.appContractTranslationFile(locale))
    )
    assertEquals(Files.readString(canonical, StandardCharsets.UTF_8), existing)
    assertEquals(Files.readString(legacy, StandardCharsets.UTF_8), existing)
  }

  /** No source catalog means there are no keys to write. */
  test("an app that says nothing gets no catalog file at all") {
    val workspace = freshWorkspace()
    syncAgainst(workspace, sourceOf(), noKey): Unit
    assert(!Files.exists(catalogPath(workspace)))
  }

  /** Reject unknown contract fields that the decoder can parse. */
  test("a translation file the schema forbids is ONE I18N_FILE_INVALID, and translations survive") {
    val workspace = freshWorkspace()
    val fake = FakeTranslationProvider(
      Map(contractIdentity("app") -> TranslatedValue.Text("Agenda"))
    )
    sync(workspace, () => Right(fake)): Unit

    val tampered = io.circe.parser
      .parse(Files.readString(contractTranslationPath(workspace), StandardCharsets.UTF_8))
      .fold(failure => fail(failure.getMessage), identity)
      .deepMerge(
        io.circe.Json.obj(
          "unknownSection" -> io.circe.Json.obj("nope" -> io.circe.Json.fromString("nope"))
        )
      )
    Files.writeString(contractTranslationPath(workspace), tampered.spaces2, StandardCharsets.UTF_8)

    val contractEntries = TranslatableContractText.entries(contractOf(workspace))
    val issues = I18nCheck.compare(
      contractEntries,
      I18nCheck.load(workspace, locale, contractEntries),
      CopySource.ContractOnly
    )
    val invalid = issues.filter(_.code == I18nCode.I18nFileInvalid)
    assertEquals(invalid.size, 1, clues(issues.map(issue => issue.code -> issue.message)))
    assertEquals(invalid.head.severity, Severity.Error)
    assertEquals(invalid.head.path, WorkspaceLayout.appContractTranslationFile(locale))

    sync(workspace, noKey): Unit
    assertEquals(readContractTranslation(workspace).byPath("app"), Some("Agenda"))
    assert(
      !Files
        .readString(contractTranslationPath(workspace), StandardCharsets.UTF_8)
        .contains("unknownSection")
    )
  }

  test("contract-only mode never touches the runtime catalog") {
    val workspace =
      freshWorkspace(Some("""{"locale":"pt-BR","messages":{"Book":"Reservar"},"enums":{}}"""))
    val report = sync(workspace, noKey)
    assertEquals(readCatalog(workspace).messages("Book"), CatalogEntry.Text("Reservar"))
    assertEquals(
      report.changes.map(_.path),
      List(WorkspaceLayout.appContractTranslationFile(locale))
    )
  }

  test("check blocks an auth override whose app copy reference is absent from the artifact") {
    val workspace = freshWorkspace()
    writeAuthOverride(workspace, "auth-login.html", "<h1>{{copy:app.missing}}</h1>")

    val report = checkAgainst(workspace, sourceOf())
    val authIssues = report.issues.filter(_.code == I18nCode.I18nAuthCopyUnknown)

    assertEquals(
      report.status,
      ReportStatus.Conflict,
      clues(report.renderHuman(ReportSubject.Translations))
    )
    assert(report.isBlocking)
    assertEquals(report.exitCode, 2)
    assertEquals(authIssues.map(_.path), List("web/auth-login.html"))
  }

  test("sync keeps an invalid auth reference blocking after it changes translation files") {
    val workspace = freshWorkspace()
    writeAuthOverride(workspace, "auth-register.js", "const label = '{{copy:app.missing}}';")

    val report = syncAgainst(workspace, sourceOf(), noKey)
    val authIssues = report.issues.filter(_.code == I18nCode.I18nAuthCopyUnknown)

    assertEquals(
      report.status,
      ReportStatus.Changed,
      clues(report.renderHuman(ReportSubject.Translations))
    )
    assert(report.changes.nonEmpty)
    assert(report.isBlocking)
    assertEquals(report.exitCode, 2)
    assertEquals(authIssues.map(_.path), List("web/auth-register.js"))
    assert(
      Files.readString(workspace.resolve("web/auth-register.js")).contains("{{copy:app.missing}}")
    )
  }

  test("sync reports malformed UTF-8 in an auth override after changing translation files") {
    val workspace = freshWorkspace()
    val authOverride = workspace.resolve("web/auth-login.html")
    Files.createDirectories(authOverride.getParent)
    Files.write(authOverride, Array(0xc3.toByte)): Unit

    val report = syncAgainst(workspace, sourceOf(), noKey)
    val fileIssues = report.issues.filter(_.code == I18nCode.I18nFileInvalid)

    assertEquals(
      report.status,
      ReportStatus.Changed,
      clues(report.renderHuman(ReportSubject.Translations))
    )
    assert(report.changes.nonEmpty)
    assert(report.isBlocking)
    assertEquals(report.exitCode, 2)
    assertEquals(fileIssues.map(_.path), List("web/auth-login.html"))
  }

  test("contract-only sync skips auth reference coverage because there is no artifact") {
    val workspace = freshWorkspace()
    writeAuthOverride(workspace, "auth-login.html", "{{copy:app.missing}}")

    val report = sync(workspace, noKey)

    assert(!report.issues.exists(_.code == I18nCode.I18nAuthCopyUnknown), clues(report.issues))
    assertEquals(report.exitCode, 0, clues(report.renderHuman(ReportSubject.Translations)))
  }

  test("sync fills the catalog the compiler scaffolded, in both shapes") {
    val workspace = freshWorkspace(
      Some(
        """{
          |  "locale": "pt-BR",
          |  "messages": {
          |    "Book": null,
          |    "{n} booking": { "one": null, "other": null },
          |    "Later": "Depois"
          |  },
          |  "enums": { "Status": { "Open": "" } }
          |}
          |""".stripMargin
      )
    )
    val fake = FakeTranslationProvider(
      Map(
        appMessageIdentity("Book") -> TranslatedValue.Text("Reservar"),
        appMessageIdentity("{n} booking") ->
          TranslatedValue.Plural("{n} agendamento", "{n} agendamentos"),
        appEnumIdentity("Status", "Open") -> TranslatedValue.Text("Aberto")
      )
    )
    val source = sourceOf(
      textEntry("Book"),
      textEntry("Later"),
      pluralEntry("{n} booking", "{n} bookings"),
      enumEntry("Status", "Open" -> "Open")
    )
    syncAgainst(workspace, source, () => Right(fake)): Unit
    val catalog = readCatalog(workspace)
    assertEquals(catalog.messages("Book"), CatalogEntry.Text("Reservar"))
    assertEquals(
      catalog.messages("{n} booking"),
      CatalogEntry.Plural("{n} agendamento", "{n} agendamentos", None)
    )
    assertEquals(catalog.messages("Later"), CatalogEntry.Text("Depois"))
    assertEquals(catalog.enums(marcel.core.EnumName("Status")), Map("Open" -> "Aberto"))
    val asked = fake.requests.flatten
      .map(work =>
        val key = work.identity match
          case I18nTranslationIdentity.App(identity) => identity.render
          case I18nTranslationIdentity.Contract(identity) => identity.render
        key -> work.kind
      )
      .toMap
    assertEquals(
      asked("{n} booking"),
      TranslationKind.Plural("{n} booking", "{n} bookings", None)
    )
    assertEquals(asked("Book"), TranslationKind.Text("Book", None))
    assertEquals(
      asked("enums.Status.Open"),
      TranslationKind.EnumLabel(marcel.core.EnumName("Status"), "Open")
    )
    assert(!asked.contains("Later"), clues(asked))
  }

  /** Null is pending; untranslated fallback does not block publishing. */
  test("no API key leaves everything null, warns, and still exits 0") {
    val workspace =
      freshWorkspace(Some("""{"locale":"pt-BR","messages":{"Book":null},"enums":{}}"""))
    val report = syncAgainst(workspace, sourceOf(textEntry("Book")), noKey)
    val warnings = report.issues.filter(_.code == I18nCode.I18nTranslatorUnavailable)
    assert(warnings.forall(_.severity == Severity.Warning), clues(warnings))
    assertEquals(
      warnings.map(_.path).distinct.sorted,
      List(
        WorkspaceLayout.appContractTranslationFile(locale),
        WorkspaceLayout.appCatalogFile(locale)
      ).sorted
    )
    assert(report.issues.exists(_.code == I18nCode.I18nPending), clues(report.issues.map(_.code)))
    assertEquals(report.issues.filter(_.severity == Severity.Error), Nil)
    assertEquals(report.exitCode, 0, clues(report.renderHuman(ReportSubject.Translations)))
  }

  test("the translator-unavailable warning names the file actually left pending") {
    val workspace = freshWorkspace()
    val report = sync(workspace, noKey)
    val warnings = report.issues.filter(_.code == I18nCode.I18nTranslatorUnavailable)
    assert(warnings.nonEmpty, clues(report.issues.map(_.code)))
    assertEquals(
      warnings.map(_.path).distinct,
      List(WorkspaceLayout.appContractTranslationFile(locale))
    )
  }

  test("a provider failure warns only for its affected translation group") {
    val workspace =
      freshWorkspace(Some("""{"locale":"pt-BR","messages":{"Book":null},"enums":{}}"""))
    val provider = new TranslationProvider[TranslationFile, I18nTranslationIdentity]:
      def run(
          groups: List[TranslationGroup[TranslationFile, I18nTranslationIdentity]],
          glossary: Glossary,
          locale: Locale
      ): TranslationRunResult[TranslationFile, I18nTranslationIdentity] =
        TranslationRunResult(
          groups.map(group =>
            group.groupIdentity match
              case TranslationFile.App =>
                TranslationGroupResult(
                  TranslationFile.App,
                  Map.empty[I18nTranslationIdentity, TranslatedValue],
                  List(TranslationFailure.Rejected("app batch rejected"))
                )
              case TranslationFile.Contract =>
                val translations = group.work.toList
                  .map(work => work.identity -> TranslatedValue.Text("Traduzido"))
                  .toMap
                TranslationGroupResult(TranslationFile.Contract, translations, Nil)
          )
        )

    val report = syncAgainst(workspace, sourceOf(textEntry("Book")), () => Right(provider))
    val warnings = report.issues.filter(_.code == I18nCode.I18nTranslatorUnavailable)

    assertEquals(warnings.map(_.path).distinct, List(WorkspaceLayout.appCatalogFile(locale)))
    assertEquals(readCatalog(workspace).messages("Book"), CatalogEntry.Pending)
    assert(readContractTranslation(workspace).entries.forall(_._2.nonEmpty))
  }

  /** A missing entry is drift, not a pending translation. */
  test("a contract entry absent from the translation file is an error, not a warning") {
    val workspace = freshWorkspace()
    sync(workspace, noKey): Unit
    val kept =
      readContractTranslation(workspace).entries.filterNot(_._1.render == "entities.service.title")
    Files.writeString(
      contractTranslationPath(workspace),
      ContractTranslation.encode(ContractTranslation(locale, kept)),
      StandardCharsets.UTF_8
    )
    val contractEntries = TranslatableContractText.entries(contractOf(workspace))
    val issues =
      I18nCheck.compare(
        contractEntries,
        I18nCheck.load(workspace, locale, contractEntries),
        CopySource.ContractOnly
      )
    val missing = issues.filter(_.code == I18nCode.TranslationMissing)
    assertEquals(missing.map(_.severity), List(Severity.Error), clues(missing))
    assert(missing.head.message.contains("entities.service.title"), clues(missing.head.message))
  }

  test("the fake provider's answers land in the file and the rest stays null") {
    val workspace = freshWorkspace()
    val fake = FakeTranslationProvider(
      Map(
        contractIdentity("entities", "service", "title") -> TranslatedValue.Text("Serviço"),
        contractIdentity("app") -> TranslatedValue.Text("Andaime de referência")
      )
    )
    sync(workspace, () => Right(fake)): Unit
    val contractTranslation = readContractTranslation(workspace)
    assertEquals(contractTranslation.byPath("entities.service.title"), Some("Serviço"))
    assertEquals(contractTranslation.byPath("app"), Some("Andaime de referência"))
    assertEquals(contractTranslation.byPath("entities.professional.title"), None)
  }

  test("a second sync never overwrites an existing translation") {
    val workspace = freshWorkspace()
    sync(
      workspace,
      () =>
        Right(
          FakeTranslationProvider(
            Map(contractIdentity("app") -> TranslatedValue.Text("Primeiro"))
          )
        )
    ): Unit
    val second = FakeTranslationProvider(
      Map(contractIdentity("app") -> TranslatedValue.Text("Segundo"))
    )
    sync(workspace, () => Right(second)): Unit
    assertEquals(readContractTranslation(workspace).byPath("app"), Some("Primeiro"))
    assert(
      !second.requests.flatten.exists {
        case TranslationWork(I18nTranslationIdentity.Contract(identity), _) =>
          identity.render == "app"
        case _ => false
      },
      clues(second.requests.size)
    )
  }

  test("repeated sync preserves Unicode keys and translations exactly") {
    val source = "🏆 Café winner — Loading… 🎉 🎊"
    val translation = "🏆 Campeão — Carregando… 🎉 🎊"
    val workspace = freshWorkspace()
    val first = FakeTranslationProvider(
      Map(appMessageIdentity(source) -> TranslatedValue.Text(translation))
    )

    syncAgainst(workspace, sourceOf(textEntry(source)), () => Right(first)): Unit
    syncAgainst(workspace, sourceOf(textEntry(source)), noKey): Unit

    assertEquals(readCatalog(workspace).messages, Map(source -> CatalogEntry.Text(translation)))
  }

  test("a translation-file entry the contract no longer has is pruned") {
    val workspace = freshWorkspace()
    sync(workspace, noKey): Unit
    val polluted = Files
      .readString(contractTranslationPath(workspace), StandardCharsets.UTF_8)
      .replaceFirst("\\{", "{\n  \"roles\": { \"ghost\": { \"title\": \"Fantasma\" } },")
    Files.writeString(contractTranslationPath(workspace), polluted, StandardCharsets.UTF_8)
    assert(readContractTranslation(workspace).byPath.contains("roles.ghost.title"))
    sync(workspace, noKey): Unit
    assert(!readContractTranslation(workspace).byPath.contains("roles.ghost.title"))
  }

  /** English is the catalog key; changed wording drops its old translation. */
  test("a catalog key no definition asks for is pruned") {
    val workspace =
      freshWorkspace(Some("""{"locale":"pt-BR","messages":{"Rare":"Raro"},"enums":{}}"""))
    syncAgainst(workspace, sourceOf(textEntry("Common")), noKey): Unit
    val catalog = readCatalog(workspace)
    assert(!catalog.messages.contains("Rare"), clues(catalog.messages.keySet))
    assertEquals(catalog.messages("Common"), CatalogEntry.Pending)
  }

  test("a renamed field with unchanged English keeps its translation") {
    val workspace =
      freshWorkspace(Some("""{"locale":"pt-BR","messages":{"Book":"Reservar"},"enums":{}}"""))
    val renamed = marcel.i18n.CopyEntry.Text("bookAction", "Book", None, Nil)
    syncAgainst(workspace, sourceOf(renamed), noKey): Unit
    assertEquals(readCatalog(workspace).messages("Book"), CatalogEntry.Text("Reservar"))
  }

  test("a malformed catalog is reported and never overwritten") {
    val workspace = freshWorkspace(Some("{ not json"))
    val before = Files.readString(catalogPath(workspace))
    val report = syncAgainst(workspace, sourceOf(textEntry("Book")), noKey)
    assertEquals(Files.readString(catalogPath(workspace)), before)
    assert(
      report.issues.exists(_.code == I18nCode.I18nFileInvalid),
      clues(report.issues.map(_.code))
    )
  }

  test("a translation whose placeholders differ from the source is rejected and stays null") {
    val draft = TranslationDraft(
      locale,
      messages = List(draftText("Hello, {name}!", None)),
      enums = Nil,
      contractEntries = Nil
    )
    val (filled, rejected) =
      I18nSync.applyAppTranslations(
        draft,
        Map(
          AppTranslationIdentity.Message("Hello, {name}!") ->
            TranslatedValue.Text("Olá, {nome}!")
        )
      )
    assertEquals(filled.messages.head.translated, None)
    assertEquals(rejected, List("Hello, {name}!"))
  }

  test("a plural answered with a single string is rejected") {
    val draft = TranslationDraft(
      locale,
      messages = List(draftPlural("{n} booking", None)),
      enums = Nil,
      contractEntries = Nil
    )
    val (filled, rejected) =
      I18nSync.applyAppTranslations(
        draft,
        Map(
          AppTranslationIdentity.Message("{n} booking") ->
            TranslatedValue.Text("{n} agendamento")
        )
      )
    assertEquals(filled.messages.head.translated, None)
    assertEquals(rejected, List("{n} booking"))
  }

  test("a valid plural is accepted in both forms") {
    val draft = TranslationDraft(
      locale,
      messages = List(draftPlural("{n} booking", None)),
      enums = Nil,
      contractEntries = Nil
    )
    val (filled, rejected) = I18nSync.applyAppTranslations(
      draft,
      Map(
        AppTranslationIdentity.Message("{n} booking") ->
          TranslatedValue.Plural("{n} agendamento", "{n} agendamentos")
      )
    )
    assertEquals(rejected, Nil)
    assertEquals(
      filled.messages.head.translated,
      Some(TranslatedValue.Plural("{n} agendamento", "{n} agendamentos"))
    )
  }

  test("the catalog draft keeps every key, sorts by key, and reads the pending shapes") {
    val existing = Catalog(
      locale,
      messages = Map(
        "Zebra" -> CatalogEntry.Pending,
        "Book" -> CatalogEntry.Text("Reservar"),
        "Blank" -> CatalogEntry.Text("   "),
        "{n} slot" -> CatalogEntry.PendingPlural
      ),
      enums = Map(marcel.core.EnumName("Status") -> Map("Open" -> "Aberto", "Closed" -> ""))
    )
    val source = sourceOf(
      textEntry("Blank"),
      textEntry("Book"),
      textEntry("Zebra"),
      pluralEntry("{n} slot", "{n} slots"),
      enumEntry("Status", "Closed" -> "Closed", "Open" -> "Open")
    )
    val (messages, enums) = I18nSync.draftApp(source, Some(existing))
    assertEquals(messages.map(_.key), List("Blank", "Book", "Zebra", "{n} slot"))
    assertEquals(messages.map(_.translated.isDefined), List(false, true, false, false))
    assertEquals(
      messages.map {
        case _: DraftMessage.Plural => "plural"
        case _: DraftMessage.Text => "text"
      },
      List("text", "text", "text", "plural")
    )
    assertEquals(
      enums.head.cases.map(value => value.caseName -> value.value),
      List("Closed" -> None, "Open" -> Some("Aberto"))
    )
  }

  /** Preserve a human-authored zero form when syncing plural translations. */
  test("a hand-written plural zero form survives a sync") {
    val existing = Catalog(
      locale,
      messages = Map(
        "{n} booking" -> CatalogEntry.Plural("{n} agendamento", "{n} agendamentos", Some("Nenhum"))
      ),
      enums = Map.empty
    )
    val source = sourceOf(pluralEntry("{n} booking", "{n} bookings"))
    val (messages, enums) = I18nSync.draftApp(source, Some(existing))
    assertEquals(
      messages.head.translated,
      Some(TranslatedValue.Plural("{n} agendamento", "{n} agendamentos", Some("Nenhum")))
    )
    val rendered =
      I18nSync.renderApp(TranslationDraft(locale, messages, enums, contractEntries = Nil))
    val decoded = io.circe.parser
      .decode[Catalog](rendered)
      .fold(failure => fail(failure.getMessage), identity)
    assertEquals(
      decoded.messages("{n} booking"),
      CatalogEntry.Plural("{n} agendamento", "{n} agendamentos", Some("Nenhum"))
    )
  }

  /** Treat {n} as renderer-owned; still check source placeholders. */
  test(
    "a plural's {n} is tolerated in both directions, and the source's own placeholders are not"
  ) {
    def applied(source: String, value: TranslatedValue) =
      I18nSync.applyAppTranslations(
        TranslationDraft(
          locale,
          messages = List(draftPlural(source, None)),
          enums = Nil,
          contractEntries = Nil
        ),
        Map(AppTranslationIdentity.Message(source) -> value)
      )

    val added =
      applied("one booking", TranslatedValue.Plural("{n} agendamento", "{n} agendamentos"))
    assertEquals(added._2, Nil, clues(added._1.messages.head.translated))

    val dropped =
      applied("{n} booking", TranslatedValue.Plural("um agendamento", "vários agendamentos"))
    assertEquals(dropped._2, Nil)

    val invented = applied(
      "{n} booking",
      TranslatedValue.Plural("{n} agendamento de {who}", "{n} agendamentos")
    )
    assertEquals(invented._2, List("{n} booking"))
  }

  test("a diagram's mermaid is never offered to the translator") {
    val draft = TranslationDraft(
      locale,
      messages = Nil,
      enums = Nil,
      contractEntries = List(
        DraftContractEntry(ContractKey.of("diagrams", "flow", "title"), "Flow", None, true),
        DraftContractEntry(
          ContractKey.of("diagrams", "flow", "mermaid"),
          "graph TD; A[Book] --> B[Pay]",
          None,
          isRequired = false
        )
      )
    )
    assertEquals(
      I18nSync.pendingContract(draft).map(_.map(_.identity.render)),
      Right(List("diagrams.flow.title"))
    )
  }

  test("a pending enum label is offered with its humanised English") {
    val draft = TranslationDraft(
      locale,
      messages = Nil,
      enums = List(
        DraftEnum(
          marcel.core.EnumName("BookingStatus"),
          "bookingStatus",
          List(DraftEnumCase("AwaitingPayment", "Awaiting payment", None))
        )
      ),
      contractEntries = Nil
    )
    val pending = I18nSync.pendingApp(draft)
    assertEquals(
      pending.map(_.map(_.identity.render)),
      Right(List("enums.BookingStatus.AwaitingPayment"))
    )
    assertEquals(
      pending,
      Right(
        List(
          TranslationWork(
            AppTranslationIdentity
              .EnumLabel(marcel.core.EnumName("BookingStatus"), "AwaitingPayment"),
            TranslationKind.EnumLabel(marcel.core.EnumName("BookingStatus"), "Awaiting payment")
          )
        )
      )
    )
  }

  test("the contract draft keeps translations, scaffolds the rest, and follows the contract") {
    val contractEntries = List(
      ContractEntry(ContractKey.of("app"), "Scheduling"),
      ContractEntry(ContractKey.of("entities", "booking", "title"), "Booking"),
      ContractEntry(ContractKey.of("rules", "no-overlap", "title"), "No overlap")
    )
    val existing = ContractTranslation(
      locale,
      List(
        ContractKey.of("app") -> Some("Agendamento"),
        ContractKey.of("entities", "booking", "title") -> Some("   "),
        ContractKey.of("roles", "ghost", "title") -> Some("Fantasma")
      ),
      Map(
        "app" -> "Scheduling",
        "entities.booking.title" -> "Booking",
        "roles.ghost.title" -> "Ghost"
      )
    )
    val draft = I18nSync.draftContract(contractEntries, Some(existing))
    assertEquals(draft.map(_.path.render), contractEntries.map(_.path.render))
    assertEquals(draft.map(_.value), List(Some("Agendamento"), None, None))
    assertEquals(I18nSync.draftContract(contractEntries, None).map(_.value), List(None, None, None))
  }

  test("contract sync offers again every blank translation that coverage reports pending") {
    val contractEntry = ContractEntry(ContractKey.of("entities", "booking", "title"), "Booking")
    ContractFixtures.blankProse.foreach { blankText =>
      val existing = ContractTranslation(
        locale,
        List(contractEntry.path -> Some(blankText)),
        Map("entities.booking.title" -> "Booking")
      )
      val coverage = ContractTranslationAnalysis.coverage(List(contractEntry), existing)
      val draft = TranslationDraft(
        locale,
        messages = Nil,
        enums = Nil,
        contractEntries = I18nSync.draftContract(List(contractEntry), Some(existing))
      )
      assertEquals(coverage.pendingKeys, List(contractEntry.path), blankText)
      assertEquals(
        I18nSync.pendingContract(draft).map(_.map(_.identity)),
        Right(List(contractEntry.path)),
        blankText
      )
    }
  }

  test("app sync treats a catalog value blank by the framework rule as untranslated") {
    ContractFixtures.blankProse.filter(_.isBlank).foreach { blankText =>
      val existing = Catalog(
        locale,
        messages = Map(
          "Book" -> CatalogEntry.Text(blankText),
          "{n} booking" -> CatalogEntry.Plural("{n} reserva", "{n} reservas", Some(blankText)),
          "{n} slot" -> CatalogEntry.Plural(blankText, "{n} vagas", None)
        ),
        enums = Map(marcel.core.EnumName("Status") -> Map("Open" -> blankText))
      )
      val source = sourceOf(
        textEntry("Book"),
        pluralEntry("{n} booking", "{n} bookings"),
        pluralEntry("{n} slot", "{n} slots"),
        enumEntry("Status", "Open" -> "Open")
      )
      val (messages, enums) = I18nSync.draftApp(source, Some(existing))
      assertEquals(
        messages.map(_.translated),
        List(None, Some(TranslatedValue.Plural("{n} reserva", "{n} reservas")), None),
        blankText
      )
      assertEquals(enums.head.cases.map(_.value), List(None), blankText)
    }
  }

  test("the contract draft drops prose whose English source changed") {
    val contractEntries = List(
      ContractEntry(
        ContractKey.of("useCases", "add-task", "description"),
        "Adds a task with required priority"
      )
    )
    val existing = ContractTranslation(
      locale,
      List(
        ContractKey.of("useCases", "add-task", "description") -> Some("Adiciona uma tarefa")
      ),
      Map("useCases.add-task.description" -> "Adds a task")
    )

    assertEquals(I18nSync.draftContract(contractEntries, Some(existing)).map(_.value), List(None))
  }

  /** Contract titles seed the glossary before translated app copy. */
  test("the glossary puts the contract's titles first and carries only translated terms") {
    val draft = TranslationDraft(
      locale,
      messages = List(
        draftText("Book", Some("Reservar")),
        draftText("Later", None),
        draftPlural("{n} slot", Some(TranslatedValue.Plural("a", "b")))
      ),
      enums = Nil,
      contractEntries = List(
        DraftContractEntry(
          ContractKey.of("entities", "booking", "title"),
          "Booking",
          Some("Agenda"),
          true
        ),
        DraftContractEntry(
          ContractKey.of("entities", "booking", "description"),
          "A booking",
          Some("Um agendamento"),
          true
        ),
        DraftContractEntry(
          ContractKey.of("rules", "no-overlap", "title"),
          "No overlap",
          None,
          true
        )
      )
    )
    assertEquals(I18nSync.glossary(draft).terms, List("Booking" -> "Agenda", "Book" -> "Reservar"))
  }

  test("the rendered contract translation is the draft, nested, and decodes back to it") {
    val draft = TranslationDraft(
      locale,
      messages = Nil,
      enums = Nil,
      contractEntries = List(
        DraftContractEntry(ContractKey.of("app"), "Scheduling", Some("Agendamento"), true),
        DraftContractEntry(ContractKey.of("entities", "booking", "title"), "Booking", None, true)
      )
    )
    val rendered = I18nSync.renderContract(draft)
    assert(rendered.endsWith("\n"), clues(rendered))
    val decoded = ContractTranslation
      .decode(rendered)
      .fold(failure => fail(failure.render), identity)
    assertEquals(decoded.locale, locale)
    assertEquals(
      decoded.entries,
      List(
        ContractKey.of("app") -> Some("Agendamento"),
        ContractKey.of("entities", "booking", "title") -> None
      )
    )
    assertEquals(
      decoded.sourceTexts,
      Map("app" -> "Scheduling", "entities.booking.title" -> "Booking")
    )
  }

  test("the rendered catalog round-trips through the framework's own codec") {
    val draft = TranslationDraft(
      locale,
      messages = List(
        draftText("Book", Some("Reservar")),
        draftText("Later", None),
        draftPlural("{n} slot", None)
      ),
      enums = List(
        DraftEnum(
          marcel.core.EnumName("Status"),
          "Status",
          List(DraftEnumCase("Open", "Open", Some("Aberto")))
        )
      ),
      contractEntries = Nil
    )
    val decoded = io.circe.parser
      .decode[Catalog](I18nSync.renderApp(draft))
      .fold(failure => fail(failure.getMessage), identity)
    assertEquals(decoded.locale, locale)
    assertEquals(decoded.messages("Book"), CatalogEntry.Text("Reservar"))
    assertEquals(decoded.messages("Later"), CatalogEntry.Pending)
    assertEquals(decoded.messages("{n} slot"), CatalogEntry.PendingPlural)
    assertEquals(decoded.enums(marcel.core.EnumName("Status")), Map("Open" -> "Aberto"))
  }

  /** Keep app and contract translations distinct when rendered keys match. */
  test("an app message spelled like a contract path stays two independent translations") {
    val workspace = freshWorkspace()
    val seen = scala.collection.mutable.ListBuffer
      .empty[TranslationGroup[TranslationFile, I18nTranslationIdentity]]
    val provider = new TranslationProvider[TranslationFile, I18nTranslationIdentity]:
      def run(
          groups: List[TranslationGroup[TranslationFile, I18nTranslationIdentity]],
          glossary: Glossary,
          locale: Locale
      ): TranslationRunResult[TranslationFile, I18nTranslationIdentity] =
        seen ++= groups
        TranslationRunResult(
          groups.map(group =>
            val translations = group.work.toList
              .map(work =>
                val value = work.identity match
                  case I18nTranslationIdentity.Contract(_) => "Agenda (contrato)"
                  case I18nTranslationIdentity.App(_) => "Agenda (app)"
                work.identity -> TranslatedValue.Text(value)
              )
              .toMap
            TranslationGroupResult(group.groupIdentity, translations, Nil)
          )
        )
    syncAgainst(workspace, sourceOf(textEntry("app")), () => Right(provider)): Unit

    val asked = seen.toList.flatMap(_.work.toList)
    assert(
      asked.exists {
        case TranslationWork(I18nTranslationIdentity.App(identity), _) =>
          identity.render == "app"
        case _ => false
      },
      clues(asked)
    )
    assert(
      asked.exists {
        case TranslationWork(I18nTranslationIdentity.Contract(identity), _) =>
          identity.render == "app"
        case _ => false
      },
      clues(asked)
    )
    assert(
      seen.toList.forall(group =>
        group.work.toList.forall {
          case TranslationWork(I18nTranslationIdentity.Contract(_), _) => true
          case _ => false
        } || group.work.toList.forall {
          case TranslationWork(I18nTranslationIdentity.App(_), _) => true
          case _ => false
        }
      ),
      clues(seen)
    )
    assertEquals(
      seen.toList.map(_.groupIdentity),
      List(TranslationFile.App, TranslationFile.Contract)
    )
    assertEquals(readCatalog(workspace).messages("app"), CatalogEntry.Text("Agenda (app)"))
    assertEquals(readContractTranslation(workspace).byPath("app"), Some("Agenda (contrato)"))
  }

  /** Reject per-file duplicates while allowing the other file to proceed. */
  test("a duplicate app identity fails before any app provider call and blocks the catalog") {
    val workspace = freshWorkspace()
    val fake = FakeTranslationProvider(
      Map(contractIdentity("app") -> TranslatedValue.Text("Agenda"))
    )
    val report =
      syncAgainst(
        workspace,
        sourceOf(enumEntry("Status", "Open" -> "Open", "Open" -> "Reopened")),
        () => Right(fake)
      )

    assert(!Files.exists(catalogPath(workspace)))
    assert(
      fake.requests.flatten.forall {
        case TranslationWork(I18nTranslationIdentity.Contract(_), _) => true
        case _ => false
      },
      clues(fake.requests.flatten)
    )
    val duplicates = report.issues.filter(_.code == I18nCode.I18nDuplicateKey)
    assertEquals(duplicates.map(_.severity), List(Severity.Error), clues(report.issues))
    assertEquals(duplicates.map(_.path), List(WorkspaceLayout.appCatalogFile(locale)))
    assert(duplicates.head.message.contains("enums.Status.Open"), clues(duplicates.head.message))
    assert(Files.isRegularFile(contractTranslationPath(workspace)))
    assertEquals(readContractTranslation(workspace).byPath("app"), Some("Agenda"))
  }

  /** Typed identities remain distinct when their rendered addresses match. */
  test("equal display strings of different kinds are not equal identities") {
    val draft = TranslationDraft(
      locale,
      messages = List(draftText("enums.Status.Open", None)),
      enums = List(
        DraftEnum(
          marcel.core.EnumName("Status"),
          "status",
          List(DraftEnumCase("Open", "Open", None))
        )
      ),
      contractEntries = Nil
    )
    assert(I18nSync.pendingApp(draft).isRight)
  }

  test("a duplicate app identity is a typed failure naming the address, never a silent pick") {
    val messageTwice = TranslationDraft(
      locale,
      messages = List(draftText("Book", None), draftText("Book", Some("Reservar"))),
      enums = Nil,
      contractEntries = Nil
    )
    assertEquals(
      I18nSync.pendingApp(messageTwice),
      Left(DuplicateTranslationIds(NonEmptyList.one("Book")))
    )

    val caseTwice = TranslationDraft(
      locale,
      messages = Nil,
      enums = List(
        DraftEnum(
          marcel.core.EnumName("Status"),
          "status",
          List(DraftEnumCase("Open", "Open", None), DraftEnumCase("Open", "Reopened", None))
        )
      ),
      contractEntries = Nil
    )
    assertEquals(
      I18nSync.pendingApp(caseTwice),
      Left(DuplicateTranslationIds(NonEmptyList.one("enums.Status.Open")))
    )
    assertEquals(
      AppTranslationIdentity.EnumLabel(marcel.core.EnumName("Status"), "Open").render,
      "enums.Status.Open"
    )
  }

  test("a duplicate contract path is a typed failure and produces no contract translation work") {
    val draft = TranslationDraft(
      locale,
      messages = Nil,
      enums = Nil,
      contractEntries = List(
        DraftContractEntry(ContractKey.of("app"), "Scheduling", None, true),
        DraftContractEntry(ContractKey.of("app"), "Scheduling again", Some("Agenda"), true)
      )
    )
    assertEquals(
      I18nSync.pendingContract(draft),
      Left(DuplicateTranslationIds(NonEmptyList.one("app")))
    )
  }

  test("each side's answers are applied only to its own half of the draft") {
    val draft = TranslationDraft(
      locale,
      messages = List(draftText("app", None)),
      enums = Nil,
      contractEntries = List(DraftContractEntry(ContractKey.of("app"), "Scheduling", None, true))
    )
    val appAnswer: Map[AppTranslationIdentity, TranslatedValue] = Map(
      AppTranslationIdentity.Message("app") -> TranslatedValue.Text("Agenda")
    )
    val contractAnswer = Map(ContractKey.of("app") -> TranslatedValue.Text("Agenda"))

    val (appFilled, appRejected) = I18nSync.applyAppTranslations(draft, appAnswer)
    assertEquals(appRejected, Nil)
    assertEquals(appFilled.messages.head.translated, Some(TranslatedValue.Text("Agenda")))
    assertEquals(appFilled.contractEntries.head.value, None)

    val (contractFilled, contractRejected) =
      I18nSync.applyContractTranslations(draft, contractAnswer)
    assertEquals(contractRejected, Nil)
    assertEquals(contractFilled.contractEntries.head.value, Some("Agenda"))
    assertEquals(contractFilled.messages.head.translated, None)
  }

  test("app identities with the same rendered address receive their own translations") {
    val workspace = freshWorkspace()
    val fake = FakeTranslationProvider(
      Map(
        appMessageIdentity("enums.Status.Open") -> TranslatedValue.Text("Mensagem"),
        appEnumIdentity("Status", "Open") -> TranslatedValue.Text("Aberto")
      )
    )
    val report = syncAgainst(
      workspace,
      sourceOf(
        textEntry("enums.Status.Open"),
        enumEntry("Status", "Open" -> "Open")
      ),
      () => Right(fake)
    )

    val catalog = readCatalog(workspace)

    assertEquals(
      report.status,
      ReportStatus.Changed,
      clues(report.renderHuman(ReportSubject.Translations))
    )
    assertEquals(catalog.messages("enums.Status.Open"), CatalogEntry.Text("Mensagem"))
    assertEquals(catalog.enums(marcel.core.EnumName("Status"))("Open"), "Aberto")
  }

  /** Contract translations must preserve each entry's source placeholders. */
  test("a contract entry's placeholder survives translation, and losing it is rejected") {
    def applied(value: String) =
      I18nSync.applyContractTranslations(
        TranslationDraft(
          locale,
          messages = Nil,
          enums = Nil,
          contractEntries = List(
            DraftContractEntry(
              ContractKey.of("useCases", "greet", "title"),
              "Hello, {name}!",
              None,
              true
            )
          )
        ),
        Map(ContractKey.of("useCases", "greet", "title") -> TranslatedValue.Text(value))
      )

    val (kept, keptRejected) = applied("Olá, {name}!")
    assertEquals(keptRejected, Nil)
    assertEquals(kept.contractEntries.head.value, Some("Olá, {name}!"))

    val (renamed, renamedRejected) = applied("Olá, {nome}!")
    assertEquals(renamedRejected, List("useCases.greet.title"))
    assertEquals(renamed.contractEntries.head.value, None)
  }

  test("a plural answered for an enum label is rejected, not silently dropped") {
    val draft = TranslationDraft(
      locale,
      messages = Nil,
      enums = List(
        DraftEnum(
          marcel.core.EnumName("Status"),
          "status",
          List(DraftEnumCase("Open", "Open", None))
        )
      ),
      contractEntries = Nil
    )
    val (filled, rejected) = I18nSync.applyAppTranslations(
      draft,
      Map(
        AppTranslationIdentity.EnumLabel(marcel.core.EnumName("Status"), "Open") ->
          TranslatedValue.Plural("Aberto", "Abertos")
      )
    )
    assertEquals(rejected, List("enums.Status.Open"))
    assertEquals(filled.enums.head.cases.head.value, None)
  }
