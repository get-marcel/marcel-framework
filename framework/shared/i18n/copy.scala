package marcel.i18n

import cats.data.NonEmptyList
import io.circe.{Decoder, DecodingFailure, Encoder, HCursor, Json}
import io.circe.syntax.*
import marcel.core.EnumName

import scala.annotation.targetName

/** The source half of i18n: what an app (or the framework) SAYS, in English, once.
  *
  * English source is code and lives here; a translation is data and lives in
  * `web/i18n/<locale>.json`. The two never swap roles: editing a Portuguese value must never need a
  * compile, and adding a new English sentence is a code change.
  *
  * A definition is declared with [[copy]], [[plural]] or [[enumCopy]], registered by name in the
  * final `CopyCatalog.complete[Schema](...)` of `app.Copy`, and consumed by `t` / `tn` / `Message`.
  * Nothing else in the framework accepts an app-authored English literal, which is what makes the
  * manifest complete.
  *
  * `Key` is the runtime catalog key as a SINGLETON type. It is what lets `CopyCatalog.complete`
  * reject two definitions that would collide on the same catalog entry without executing a line of
  * the app: the declaration macros put the key in the type, and the completeness macro reads it
  * back off each listed field.
  */
sealed trait CopyDefinition:
  type Key <: String

/** A user-visible English sentence. `Names` is the tuple of its `{placeholder}` names, in the order
  * they first appear — `copy("Hello, {name}!")` has type `CopyText["name" *: EmptyTuple]`, and a
  * sentence with no placeholders has type `CopyText[EmptyTuple]`, which is what framework APIs ask
  * for when they take a fixed label.
  */
final class CopyText[Names <: Tuple] private[i18n] (
    val source: String,
    val context: Option[String],
    val placeholders: List[String]
) extends CopyDefinition:
  /** The runtime catalog key: the English source, prefixed with `<context>|` when there is one. */
  def key: String = CopyKey.text(source, context)

object CopyText:
  /** Not for app code: [[copy]] is the only declaration entry point, and it is what checks the
    * literal, parses the placeholders and fixes `Names` and `Key`.
    */
  private[i18n] def of[Names <: Tuple, K <: String](
      source: String,
      context: Option[String],
      placeholders: List[String]
  ): CopyText[Names] { type Key = K } =
    // The cast only fixes an ERASED phantom member; `copy`'s macro is what computes `K`, and it
    // computes it from the very same source/context this constructor stores.
    new CopyText[Names](source, context, placeholders)
      .asInstanceOf[CopyText[Names] { type Key = K }]

/** A copy definition whose placeholders are typed and filled by position, declared with the
  * `copy(source, "name" -> param[A], ...)` form:
  *
  * {{{
  * object Copy:
  *   val reviewMonth = copy("Review: {period}", "period" -> param[YearMonth](DateFormat.MonthYear))
  *
  * // In a view: the active UI locale renders it.
  * text(Copy.reviewMonth(month))                                   // "Revisão: novembro de 2026"
  * text(Copy.reviewMonth(Arg(month, DateFormat.ShortMonthYear)))   // "Revisão: nov de 2026"
  * // Anywhere: a locale-independent value to persist, send or render later.
  * val message: Message = Copy.reviewMonth.message(month)
  * }}}
  *
  * `Args` is the tuple of call-site types in the order the parameters are declared, which is
  * independent of where a translation puts each placeholder. Calling it needs a `given Messages`: a
  * browser view has one for the catalog installed when the call runs, and JVM code binds its own.
  * Like `t`, a browser call in a field evaluated when its owner is constructed is a compile error.
  * Translated text is refused as an argument.
  */
final class TypedCopy[Args <: Tuple] private[i18n] (
    val source: String,
    val placeholders: List[String],
    params: => CopyParams[Args]
) extends CopyDefinition:
  private lazy val parameters = params

  def key: String = CopyKey.text(source, None)

  inline def apply[Supplied <: Tuple](inline args: Supplied)(using
      messages: Messages
  )(using
      conforms: Supplied <:< Args,
      isData: PlaceholderData[Supplied]
  ): Translated = messages(message(args))

  @targetName("applyOne")
  inline def apply[A](inline arg: A)(using
      messages: Messages
  )(using
      conforms: Tuple1[A] <:< Args,
      isData: PlaceholderData[Tuple1[A]]
  ): Translated = messages(message(Tuple1(arg)))

  inline def message[Supplied <: Tuple](inline args: Supplied)(using
      conforms: Supplied <:< Args,
      isData: PlaceholderData[Supplied]
  ): Message =
    buildMessage(conforms(checkedArguments(args)))

  @targetName("messageOne")
  inline def message[A](inline arg: A)(using
      conforms: Tuple1[A] <:< Args,
      isData: PlaceholderData[Tuple1[A]]
  ): Message = message(Tuple1(arg))

  private def buildMessage(args: Args): Message =
    Message.Text(source, parameters.encode(args).toMap)

  private inline def checkedArguments[Supplied <: Tuple](inline args: Supplied): Supplied =
    ${ CopyMacro.checkTypedArguments('args) }

object TypedCopy:
  private[i18n] def of[Args <: Tuple, K <: String](
      source: String,
      placeholders: List[String],
      params: => CopyParams[Args]
  ): TypedCopy[Args] { type Key = K } =
    // The macro fixes the erased phantom key from the same source string.
    new TypedCopy[Args](source, placeholders, params).asInstanceOf[TypedCopy[Args] { type Key = K }]

/** A count-dependent English sentence. Both forms are kept: the `one` form is the catalog key, and
  * the `other` form is what a translator has to see to produce a correct plural — losing it is one
  * of the reasons the append-only locale file could not be the source of truth.
  *
  * `{n}` is injected by the renderer and is never an app-supplied argument, so it is not part of
  * `Names`.
  */
final class CopyPlural[Names <: Tuple] private[i18n] (
    val one: String,
    val other: String,
    val context: Option[String],
    val placeholders: List[String]
) extends CopyDefinition:
  def key: String = CopyKey.text(one, context)

object CopyPlural:
  private[i18n] def of[Names <: Tuple, K <: String](
      one: String,
      other: String,
      context: Option[String],
      placeholders: List[String]
  ): CopyPlural[Names] { type Key = K } =
    new CopyPlural[Names](one, other, context, placeholders)
      .asInstanceOf[CopyPlural[Names] { type Key = K }]

/** English labels for a Scala 3 enum, keyed by TYPE and CASE rather than by English text.
  *
  * The catalog section is `enums.<enumName>.<caseName>`, and both halves come from here.
  *
  * Declare each given in `Copy` and list it in `Copy.definitions`; translations cover only the
  * enums listed there:
  *
  * {{{
  * object Copy:
  *   given bookingStatus: EnumCopy[BookingStatus] = enumCopy[BookingStatus]
  *   given currency: EnumCopy[Currency] =
  *     enumCopy[Currency].withLabels(Currency.BRL -> "Brazilian real")
  *   val definitions = CopyCatalog.complete[Schema](bookingStatus, currency)
  * }}}
  */
sealed trait EnumCopy[E] extends CopyDefinition:
  /** The enum's simple type name, e.g. `"BookingStatus"`. Catalog section name. */
  def enumName: EnumName

  def cases: List[E] = nonEmptyCases.toList

  private[marcel] def nonEmptyCases: NonEmptyList[E]

  /** The stable wire/case name, e.g. `"AwaitingPayment"`. Catalog key inside the section. */
  def caseName(value: E): String

  /** The English SOURCE label: the humanised case name unless the app overrode it. */
  private[marcel] def label(value: E): String

  private[marcel] def caseLabels: List[EnumCaseCopy] =
    cases.map(value => EnumCaseCopy(caseName(value), label(value)))

object EnumCopy:
  /** Not for app code: [[enumCopy]] is the declaration entry point. */
  private[i18n] def of[E](
      name: EnumName,
      allCases: NonEmptyList[E],
      nameOf: E => String,
      labelOf: E => String
  ): EnumCopy[E] =
    new EnumCopy[E]:
      def enumName: EnumName = name
      private[marcel] def nonEmptyCases: NonEmptyList[E] = allCases
      def caseName(value: E): String = nameOf(value)
      private[marcel] def label(value: E): String = labelOf(value)

  /** `"AwaitingPayment"` -> `"Awaiting payment"`, `"NoShow"` -> `"No show"`, `"BRL"` -> `"BRL"`.
    *
    * An all-caps word is an acronym and is left alone; everything else is split on camel-case humps
    * and reads as one sentence-cased phrase.
    */
  def humanise(caseName: String): String =
    splitWords(caseName) match
      case Nil => caseName
      case first :: rest =>
        (capitaliseFirst(first) :: rest.map(word =>
          if isAcronym(word) then word else word.toLowerCase
        )).mkString(" ")

  private def isAcronym(word: String): Boolean =
    word.lengthIs > 1 && word.forall(char => !char.isLetter || char.isUpper)

  private def capitaliseFirst(word: String): String =
    if word.isEmpty then word else word.head.toUpper.toString + word.tail

  /** Split on `_` and on camel-case humps, keeping acronym runs together (`"USDAccount"` ->
    * `["USD", "Account"]`).
    */
  private def splitWords(name: String): List[String] =
    name
      .split('_')
      .toList
      .filter(_.nonEmpty)
      .flatMap { segment =>
        val boundaries = segment.indices.filter { index =>
          index > 0 && segment(index).isUpper && {
            val previous = segment(index - 1)
            val startsNewHump = !previous.isUpper
            val endsAcronym =
              previous.isUpper && index + 1 < segment.length && segment(index + 1).isLower
            startsNewHump || endsAcronym
          }
        }
        val starts = 0 +: boundaries
        val ends = boundaries :+ segment.length
        starts.zip(ends).map((from, until) => segment.substring(from, until)).toList
      }
      .filter(_.nonEmpty)

/** Arguments captured against a definition, for the APIs that cannot render at the point of
  * declaration — a custom validation code whose `{max}` is only known when the rule runs.
  *
  * A typed wrapper around the argument map and nothing more: it declares no semantic argument
  * types, it just proves the names were checked against the definition that will consume them.
  */
final class CopyArgs[Names <: Tuple] private[i18n] (val values: Map[String, Arg])

object CopyArgs:
  /** What `definition.args(...)` expands to once the macro has checked the names against the
    * definition.
    *
    * `private[marcel]` and still reachable from a generated app, because a quoted expression is
    * typed where the macro is defined and spliced already typed. An app that could call this
    * directly could hand a `ValidationCode["max" *: EmptyTuple]` a map with no `max` in it, which
    * is precisely the proof this type exists to carry.
    */
  private[marcel] def of[Names <: Tuple](values: Map[String, Arg]): CopyArgs[Names] =
    new CopyArgs[Names](values)

  /** No arguments at all — the only `CopyArgs` a caller can build without a definition, because it
    * satisfies every definition that declares nothing.
    */
  val none: CopyArgs[EmptyTuple] = new CopyArgs[EmptyTuple](Map.empty)

/** One case of an enum as the manifest registers it: the stable wire name and the actual English
  * label AFTER `withLabels`, which is what the translator must be shown.
  */
final case class EnumCaseCopy(caseName: String, label: String)

object EnumCaseCopy:
  given Encoder[EnumCaseCopy] = entry =>
    Json.obj("case" -> entry.caseName.asJson, "label" -> entry.label.asJson)

  given Decoder[EnumCaseCopy] = (cursor: HCursor) =>
    for
      caseName <- cursor.get[String]("case")
      label <- cursor.get[String]("label")
    yield EnumCaseCopy(caseName, label)

/** One registered definition: everything the source manifest knows about it, addressed by the field
  * id it was declared under in `app.Copy`.
  *
  * The id is a STABLE address for consumers that cannot name Scala values — the auth-page assets, a
  * diagnostic — and is deliberately not the runtime key: the runtime key stays gettext-like
  * (English source), so a persisted [[Message]] keeps meaning something in every locale.
  */
enum CopyEntry:
  /** The field name this definition was declared under in the manifest. */
  def id: String

  case Text(
      override val id: String,
      source: String,
      context: Option[String],
      placeholders: List[String]
  )
  case Plural(
      override val id: String,
      one: String,
      other: String,
      context: Option[String],
      placeholders: List[String]
  )
  case Enum(override val id: String, enumName: EnumName, cases: List[EnumCaseCopy])

  /** The catalog address this entry owns: a message key, or an enum SECTION name. Two entries with
    * the same one cannot coexist in a catalog, which is what [[CopyCatalog.of]] rejects.
    */
  def key: String = this match
    case Text(_, source, context, _) => CopyKey.text(source, context)
    case Plural(_, one, _, context, _) => CopyKey.text(one, context)
    case Enum(_, enumName, _) => CopyKey.enumSection(enumName)

object CopyEntry:
  given Encoder[CopyEntry] =
    case CopyEntry.Text(id, source, context, placeholders) =>
      Json
        .obj(
          "id" -> id.asJson,
          "kind" -> "text".asJson,
          "key" -> CopyKey.text(source, context).asJson,
          "source" -> source.asJson,
          "placeholders" -> placeholders.asJson
        )
        .deepMerge(contextJson(context))
    case CopyEntry.Plural(id, one, other, context, placeholders) =>
      Json
        .obj(
          "id" -> id.asJson,
          "kind" -> "plural".asJson,
          "key" -> CopyKey.text(one, context).asJson,
          "one" -> one.asJson,
          "other" -> other.asJson,
          "placeholders" -> placeholders.asJson
        )
        .deepMerge(contextJson(context))
    case CopyEntry.Enum(id, enumName, cases) =>
      Json.obj(
        "id" -> id.asJson,
        "kind" -> "enum".asJson,
        "key" -> CopyKey.enumSection(enumName).asJson,
        "enumName" -> enumName.value.asJson,
        "cases" -> cases.asJson
      )

  given Decoder[CopyEntry] = (cursor: HCursor) =>
    cursor.get[String]("kind").flatMap {
      case "text" =>
        for
          id <- cursor.get[String]("id")
          source <- cursor.get[String]("source")
          context <- cursor.get[Option[String]]("context")
          placeholders <- cursor.getOrElse[List[String]]("placeholders")(Nil)
        yield CopyEntry.Text(id, source, context, placeholders)
      case "plural" =>
        for
          id <- cursor.get[String]("id")
          one <- cursor.get[String]("one")
          other <- cursor.get[String]("other")
          context <- cursor.get[Option[String]]("context")
          placeholders <- cursor.getOrElse[List[String]]("placeholders")(Nil)
        yield CopyEntry.Plural(id, one, other, context, placeholders)
      case "enum" =>
        for
          id <- cursor.get[String]("id")
          enumName <- cursor.get[String]("enumName")
          cases <- cursor.get[List[EnumCaseCopy]]("cases")
        yield CopyEntry.Enum(id, EnumName(enumName), cases)
      case other => Left(DecodingFailure(s"unknown copy definition kind: '$other'", cursor.history))
    }

  // Absent rather than null: most sentences have no context, and the printer's output is read by a
  // human as often as by the CLI.
  private def contextJson(context: Option[String]): Json =
    context.fold(Json.obj())(value => Json.obj("context" -> value.asJson))

/** How a definition addresses its runtime translation. Gettext-like on purpose: the key IS the
  * English source, so a message persisted in an event log still means something when the app's
  * locale list changes, and a translator never sees an invented identifier.
  */
object CopyKey:
  def text(source: String, context: Option[String]): String =
    context.fold(source)(value => s"$value|$source")

  def enumSection(enumName: EnumName): String = s"enums.${enumName.value}"

  def enumCase(enumName: EnumName, caseName: String): String =
    s"${enumSection(enumName)}.$caseName"

/** Why a list of registered definitions is not a manifest. Reported by the completeness macro at
  * the `CopyCatalog.complete[Schema](...)` call site.
  */
enum CopyCatalogProblem:
  case DuplicateId(id: String)
  case DuplicateKey(key: String, ids: List[String])

  def render: String = this match
    case DuplicateId(id) => s"'$id' is registered twice"
    case DuplicateKey(key, ids) =>
      s"${ids.mkString(" and ")} both produce the catalog key '$key' — " +
        "give one of them a `context` so the two meanings can be translated apart"

/** The authoritative English surface of one ownership domain: an app's `Copy`, or the framework's
  * own [[FrameworkCopy]].
  *
  * An ordered SEQUENCE, not a map: a map silently keeps the last of two colliding definitions, and
  * the whole point of the manifest is to report both. [[of]] validates first and builds the lookup
  * maps second.
  */
final class CopyCatalog private (val entries: List[CopyEntry]):

  private val entriesById: Map[String, CopyEntry] = entries.map(entry => entry.id -> entry).toMap

  private val enumSections: Map[EnumName, CopyEntry.Enum] = entries.collect {
    case section: CopyEntry.Enum => section.enumName -> section
  }.toMap

  def isEmpty: Boolean = entries.isEmpty

  /** The definition registered under a field id — how a non-Scala asset (`{{copy:app.signIn}}`) and
    * a diagnostic address one.
    */
  def byId(id: String): Option[CopyEntry] = entriesById.get(id)

  /** The English label of one enum case, as the app declared it (including `withLabels`). The
    * fallback for schema-driven rendering, where only the enum's type name and case name survive.
    */
  def enumLabel(enumName: EnumName, caseName: String): Option[String] =
    enumSections.get(enumName).flatMap(_.cases.find(_.caseName == caseName)).map(_.label)

  def messages: List[CopyEntry] = entries.filter {
    case CopyEntry.Enum(_, _, _) => false
    case _ => true
  }

  def enums: List[CopyEntry.Enum] = entries.collect { case section: CopyEntry.Enum => section }

object CopyCatalog:
  private case class DocumentHeader(protocolVersion: Int) derives Decoder

  private case class Document(protocolVersion: Int, definitions: List[CopyEntry])
      derives Decoder,
        Encoder

  /** The one protocol version [[CopyCatalogPrinter]] emits and `marcel i18n` accepts. Bump it when
    * the document below changes shape; the CLI rejects anything else rather than guessing.
    */
  val ProtocolVersion: Int = 1

  val empty: CopyCatalog = new CopyCatalog(Nil)

  /** Closes `app.Copy`: the explicit, ordered inventory of everything the app says in English.
    *
    * Written out rather than derived so an agent and a reviewer can see the whole surface in one
    * place, and checked at compile time so the visibility costs nothing. The macro refuses a
    * definition this object declares but does not list, a definition listed twice, anything that is
    * not a plain reference to one of its own definitions, a `definitions` that is not the object's
    * last field, two definitions that would land on the same catalog entry, and a schema enum with
    * no `EnumCopy`.
    *
    * The expansion is pure: it builds an ordinary value and touches nothing else.
    */
  inline def complete[S](inline definitions: CopyDefinition*): CopyCatalog =
    ${ CopyMacro.appCompleteImpl[S]('definitions) }

  private[i18n] inline def completeFramework(inline definitions: CopyDefinition*): CopyCatalog =
    ${ CopyMacro.frameworkCompleteImpl('definitions) }

  /** The smart constructor. Rejects the two collisions a raw map would swallow: the same field id
    * registered twice, and two different definitions addressing one catalog entry.
    */
  def of(entries: List[CopyEntry]): Either[List[CopyCatalogProblem], CopyCatalog] =
    val duplicateIds = entries
      .groupBy(_.id)
      .collect { case (id, group) if group.sizeIs > 1 => CopyCatalogProblem.DuplicateId(id) }
      .toList
      .sortBy(_.render)
    val duplicateKeys = entries
      .groupBy(_.key)
      .collect {
        case (key, group) if group.sizeIs > 1 =>
          CopyCatalogProblem.DuplicateKey(key, group.map(_.id).sorted)
      }
      .toList
      .sortBy(_.render)
    val problems = duplicateIds ++ duplicateKeys
    if problems.isEmpty then Right(new CopyCatalog(entries)) else Left(problems)

  /** What `CopyCatalog.complete[Schema](...)` expands to. The macro has already rejected every
    * collision [[of]] can find, so a `Left` here means the expansion and this constructor disagree
    * — a framework bug, not something a caller can recover from.
    */
  private[marcel] def registered(entries: List[CopyEntry]): CopyCatalog =
    of(entries) match
      case Right(catalog) => catalog
      case Left(problems) =>
        throw IllegalStateException(
          s"copy manifest is inconsistent: ${problems.map(_.render).mkString("; ")}"
        )

  /** The versioned document `marcel.i18n.CopyCatalogPrinter` writes to stdout and `marcel i18n`
    * decodes. Deterministic: entries keep declaration order, which is the order the manifest lists
    * them in.
    */
  def encode(catalog: CopyCatalog): Json =
    Document(ProtocolVersion, catalog.entries).asJson

  def decode(json: Json): Either[CopyCatalogUndecodable, CopyCatalog] =
    for
      header <- json
        .as[DocumentHeader]
        .left
        .map(failure => CopyCatalogUndecodable.Malformed(failure.getMessage))
      _ <- Either.cond(
        header.protocolVersion == ProtocolVersion,
        (),
        CopyCatalogUndecodable.UnsupportedProtocolVersion(
          header.protocolVersion,
          ProtocolVersion
        )
      )
      document <- json
        .as[Document]
        .left
        .map(failure => CopyCatalogUndecodable.Malformed(failure.getMessage))
      catalog <- of(document.definitions).left.map(CopyCatalogUndecodable.Inconsistent(_))
    yield catalog

/** Why a printed manifest document could not be read back.
  *
  * A version this tool does not speak is deliberately its own case: it means the app was built
  * against a framework whose printer emits a different document, and the answer is to rebuild the
  * artifact — not to guess at fields that may have moved.
  */
enum CopyCatalogUndecodable:
  case Malformed(detail: String)
  case UnsupportedProtocolVersion(found: Int, supported: Int)
  case Inconsistent(problems: List[CopyCatalogProblem])

  def render: String = this match
    case Malformed(detail) => detail
    case UnsupportedProtocolVersion(found, supported) =>
      s"unsupported copy-catalog protocol version $found (this tool speaks $supported)"
    case Inconsistent(problems) => problems.map(_.render).mkString("; ")
