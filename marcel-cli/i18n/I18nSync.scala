package marcel.cli.i18n

import cats.data.NonEmptyList
import marcel.core.EnumName
import marcel.cli.contract.model.NonBlankText
import marcel.i18n.{Catalog, CatalogEntry, CopyCatalog, CopyEntry, CopyKey, EnumCaseCopy, Locale}

/** Text and plural drafts keep their distinct source and answer shapes. */
enum DraftMessage:
  def id: String

  /** Kept separate from source text until [[key]] builds the identity. */
  def context: Option[String]

  def placeholders: List[String]

  case Text(
      override val id: String,
      english: String,
      override val context: Option[String],
      override val placeholders: List[String],
      value: Option[String]
  )

  case Plural(
      override val id: String,
      one: String,
      other: String,
      override val context: Option[String],
      override val placeholders: List[String],
      value: Option[TranslatedValue.Plural]
  )

  def key: String = this match
    case Text(_, english, context, _, _) => CopyKey.text(english, context)
    case Plural(_, one, _, context, _, _) => CopyKey.text(one, context)

  def translated: Option[TranslatedValue] = this match
    case Text(_, _, _, _, value) => value.map(TranslatedValue.Text(_))
    case Plural(_, _, _, _, _, value) => value

  def isPending: Boolean = translated.isEmpty

final case class DraftEnumCase(caseName: String, english: String, value: Option[String])

final case class DraftEnum(enumName: EnumName, id: String, cases: List[DraftEnumCase])

final case class DraftContractEntry(
    path: ContractKey,
    english: String,
    value: Option[String],
    isRequired: Boolean
)

/** Typed keys distinguish messages, enum labels, and contract paths. */
enum AppTranslationIdentity:
  case Message(key: String)

  case EnumLabel(enumName: EnumName, caseName: String)

  def render: String = this match
    case Message(key) => key
    case EnumLabel(enumName, caseName) => CopyKey.enumCase(enumName, caseName)

/** Duplicate identities prevent a file map from silently dropping an entry. */
final case class DuplicateTranslationIds(addresses: NonEmptyList[String])

/** Both files reconcile from their manifest or contract source of truth. */
final case class TranslationDraft(
    locale: Locale,
    messages: List[DraftMessage],
    enums: List[DraftEnum],
    contractEntries: List[DraftContractEntry]
)

object I18nSync:

  /** Preserve values only when identity and text/plural shape match. */
  def draftApp(source: CopyCatalog, existing: Option[Catalog]): (
      List[DraftMessage],
      List[DraftEnum]
  ) =
    val catalog = existing.getOrElse(Catalog(Locale.En, Map.empty, Map.empty))
    val messages = source.messages.flatMap {
      case CopyEntry.Text(id, english, context, placeholders) =>
        List(
          DraftMessage.Text(
            id = id,
            english = english,
            context = context,
            placeholders = placeholders,
            value = translatedText(catalog, CopyKey.text(english, context))
          )
        )
      case CopyEntry.Plural(id, one, other, context, placeholders) =>
        List(
          DraftMessage.Plural(
            id = id,
            one = one,
            other = other,
            context = context,
            placeholders = placeholders,
            value = translatedPlural(catalog, CopyKey.text(one, context))
          )
        )
      case CopyEntry.Enum(_, _, _) => Nil
    }
    val enums = source.enums.map { section =>
      val translated = catalog.enums.getOrElse(section.enumName, Map.empty)
      DraftEnum(
        enumName = section.enumName,
        id = section.id,
        cases = section.cases.map(value =>
          DraftEnumCase(
            caseName = value.caseName,
            english = value.label,
            value = translated.get(value.caseName).filterNot(_.isBlank)
          )
        )
      )
    }
    (messages, enums)

  // The framework's pending rule, so sync offers what `i18n check` reports.
  private def translatedText(catalog: Catalog, key: String): Option[String] =
    catalog.messages.get(key).filterNot(Catalog.isPendingEntry).collect {
      case CatalogEntry.Text(value) => value
    }

  private def translatedPlural(catalog: Catalog, key: String): Option[TranslatedValue.Plural] =
    catalog.messages.get(key).filterNot(Catalog.isPendingEntry).collect {
      case CatalogEntry.Plural(one, other, zero) =>
        TranslatedValue.Plural(one, other, zero.filterNot(_.isBlank))
    }

  def draftContract(
      contractEntries: List[ContractEntry],
      existing: Option[ContractTranslation]
  ): List[DraftContractEntry] =
    val translated = existing.fold(Map.empty[String, Option[String]])(_.byPath)
    val sourceTexts = existing.fold(Map.empty[String, String])(_.sourceTexts)
    contractEntries.map { entry =>
      val path = entry.path.render
      val hasCurrentSource = sourceTexts.get(path).contains(entry.english)
      DraftContractEntry(
        path = entry.path,
        english = entry.english,
        // Reject values translated from an older English source.
        value = translated
          .getOrElse(path, None)
          .filterNot(NonBlankText.isBlank)
          .filter(_ => hasCurrentSource),
        isRequired = entry.isRequired
      )
    }

  /** Duplicate identities anywhere in the catalog fail the whole app side. */
  def pendingApp(
      draft: TranslationDraft
  ): Either[DuplicateTranslationIds, List[TranslationWork[AppTranslationIdentity]]] =
    val identities = draft.messages.map(message => AppTranslationIdentity.Message(message.key)) ++
      draft.enums.flatMap(declared =>
        declared.cases.map(value =>
          AppTranslationIdentity.EnumLabel(declared.enumName, value.caseName)
        )
      )
    // Compare typed identities before rendering diagnostic addresses.
    val identityCounts = identities.groupBy(identity).view.mapValues(_.size).toMap
    identities.distinct.filter(id => identityCounts(id) > 1) match
      case first :: rest =>
        Left(DuplicateTranslationIds(NonEmptyList(first.render, rest.map(_.render))))
      case Nil =>
        val messageItems = draft.messages.filter(_.isPending).map {
          case message @ DraftMessage.Text(_, english, context, _, _) =>
            TranslationWork(
              AppTranslationIdentity.Message(message.key),
              TranslationKind.Text(english, context)
            )
          case message @ DraftMessage.Plural(_, one, other, context, _, _) =>
            TranslationWork(
              AppTranslationIdentity.Message(message.key),
              TranslationKind.Plural(one, other, context)
            )
        }
        val enumItems = draft.enums.flatMap { declared =>
          declared.cases
            .filter(_.value.isEmpty)
            .map(value =>
              TranslationWork(
                AppTranslationIdentity.EnumLabel(declared.enumName, value.caseName),
                TranslationKind.EnumLabel(declared.enumName, value.english)
              )
            )
        }
        Right(messageItems ++ enumItems)

  /** Diagrams are excluded; translated labels can invalidate Mermaid syntax. */
  def pendingContract(
      draft: TranslationDraft
  ): Either[DuplicateTranslationIds, List[TranslationWork[ContractKey]]] =
    // Compare typed keys before rendering diagnostic addresses.
    val paths = draft.contractEntries.map(_.path)
    val pathCounts = paths.groupBy(identity).view.mapValues(_.size).toMap
    paths.distinct.filter(path => pathCounts(path) > 1) match
      case first :: rest =>
        Left(DuplicateTranslationIds(NonEmptyList(first.render, rest.map(_.render))))
      case Nil =>
        Right(
          draft.contractEntries
            .filter(entry => entry.value.isEmpty && entry.isRequired)
            .map(entry =>
              TranslationWork(
                entry.path,
                TranslationKind.Contract(entry.path, entry.english)
              )
            )
        )

  def glossary(draft: TranslationDraft): Glossary =
    val titles = draft.contractEntries.collect {
      case entry if entry.path.segments.lastOption.contains("title") && entry.value.isDefined =>
        entry.english -> entry.value.get
    }
    val rest = draft.messages.collect { case DraftMessage.Text(_, english, _, _, Some(value)) =>
      english -> value
    }
    Glossary.of(titles, rest)

  /** Reuse catalog coverage so sync and check enforce identical value rules. */
  private def acceptedValue(
      locale: Locale,
      definition: CopyEntry,
      value: TranslatedValue
  ): Option[TranslatedValue] =
    val candidate = definition match
      case CopyEntry.Enum(_, enumName, cases) =>
        value match
          // Reject plural answers instead of flattening them to text.
          case TranslatedValue.Plural(_, _, _) => None
          case TranslatedValue.Text(label) =>
            Some(Catalog(locale, Map.empty, Map(enumName -> Map(cases.head.caseName -> label))))
      case _ =>
        val entry = value match
          case TranslatedValue.Text(text) => CatalogEntry.Text(text)
          case TranslatedValue.Plural(one, other, zero) => CatalogEntry.Plural(one, other, zero)
        Some(Catalog(locale, Map(definition.key -> entry), Map.empty))
    candidate
      .filter { judged =>
        marcel.i18n.CatalogCoverage
          .of(CopyCatalog.registered(List(definition)), judged)
          .forall(problem => !problem.isError)
      }
      .map(_ => value)

  /** Applies only app-copy answers; rejected values stay pending. */
  def applyAppTranslations(
      draft: TranslationDraft,
      translations: Map[AppTranslationIdentity, TranslatedValue]
  ): (TranslationDraft, List[String]) =
    val rejected = List.newBuilder[String]

    def accepted(
        key: String,
        definition: CopyEntry,
        value: TranslatedValue
    ): Option[TranslatedValue] =
      val judged = acceptedValue(draft.locale, definition, value)
      if judged.isEmpty then rejected += key
      judged

    val messages = draft.messages.map {
      case message @ DraftMessage.Text(_, _, _, _, Some(_)) => message
      case message @ DraftMessage.Text(_, _, _, _, None) =>
        translations
          .get(AppTranslationIdentity.Message(message.key))
          .flatMap(value => accepted(message.key, definitionOf(message), value))
          .flatMap {
            case TranslatedValue.Text(text) => Some(text)
            // CatalogCoverage already reports this shape mismatch.
            case TranslatedValue.Plural(_, _, _) => None
          }
          .fold(message)(text => message.copy(value = Some(text)))
      case message @ DraftMessage.Plural(_, _, _, _, _, Some(_)) => message
      case message @ DraftMessage.Plural(_, _, _, _, _, None) =>
        translations
          .get(AppTranslationIdentity.Message(message.key))
          .flatMap(value => accepted(message.key, definitionOf(message), value))
          .flatMap {
            case plural: TranslatedValue.Plural => Some(plural)
            case TranslatedValue.Text(_) => None
          }
          .fold(message)(plural => message.copy(value = Some(plural)))
    }
    val enums = draft.enums.map { declared =>
      declared.copy(cases = declared.cases.map { value =>
        if value.value.isDefined then value
        else
          val key = CopyKey.enumCase(declared.enumName, value.caseName)
          translations
            .get(AppTranslationIdentity.EnumLabel(declared.enumName, value.caseName))
            .flatMap(accepted(key, definitionOf(declared, value), _))
            .collect { case TranslatedValue.Text(text) => value.copy(value = Some(text)) }
            .getOrElse(value)
      })
    }
    (draft.copy(messages = messages, enums = enums), rejected.result())

  /** Applies only contract answers; entries accept text values. */
  def applyContractTranslations(
      draft: TranslationDraft,
      translations: Map[ContractKey, TranslatedValue]
  ): (TranslationDraft, List[String]) =
    val rejected = List.newBuilder[String]
    val contractEntries = draft.contractEntries.map { entry =>
      if entry.value.isDefined then entry
      else
        val key = entry.path.render
        translations
          .get(entry.path)
          .flatMap { value =>
            val placeholders = Catalog.placeholderNames(entry.english)
            val judged =
              acceptedValue(
                draft.locale,
                CopyEntry.Text(key, entry.english, None, placeholders),
                value
              )
            if judged.isEmpty then rejected += key
            judged
          }
          .collect { case TranslatedValue.Text(text) => entry.copy(value = Some(text)) }
          .getOrElse(entry)
    }
    (draft.copy(contractEntries = contractEntries), rejected.result())

  private def definitionOf(message: DraftMessage): CopyEntry = message match
    case DraftMessage.Text(id, english, context, placeholders, _) =>
      CopyEntry.Text(id, english, context, placeholders)
    case DraftMessage.Plural(id, one, other, context, placeholders, _) =>
      CopyEntry.Plural(id, one, other, context, placeholders)

  private def definitionOf(declared: DraftEnum, value: DraftEnumCase): CopyEntry =
    CopyEntry.Enum(
      declared.id,
      declared.enumName,
      List(EnumCaseCopy(value.caseName, value.english))
    )

  /** Retain pending entries as nulls, empty plurals, or blank labels. */
  def catalogOf(draft: TranslationDraft): Catalog =
    Catalog(
      locale = draft.locale,
      messages = draft.messages.map { message =>
        message.key -> (message match
          case DraftMessage.Text(_, _, _, _, None) => CatalogEntry.Pending
          case DraftMessage.Text(_, _, _, _, Some(value)) => CatalogEntry.Text(value)
          case DraftMessage.Plural(_, _, _, _, _, None) => CatalogEntry.PendingPlural
          case DraftMessage.Plural(_, _, _, _, _, Some(value)) =>
            CatalogEntry.Plural(value.one, value.other, value.zero))
      }.toMap,
      enums = draft.enums.map { declared =>
        declared.enumName ->
          declared.cases.map(value => value.caseName -> value.value.getOrElse("")).toMap
      }.toMap
    )

  /** Render with the framework writer for deterministic runtime output. */
  def renderApp(draft: TranslationDraft): String = Catalog.render(catalogOf(draft))

  def renderContract(draft: TranslationDraft): String =
    ContractTranslation.encode(
      ContractTranslation(
        draft.locale,
        draft.contractEntries.map(entry => entry.path -> entry.value),
        draft.contractEntries.map(entry => entry.path.render -> entry.english).toMap
      )
    )
