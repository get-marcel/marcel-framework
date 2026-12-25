package marcel.i18n

import io.circe.{ACursor, Codec, Decoder, DecodingFailure, HCursor, Json}
import io.circe.syntax.*
import marcel.codec.Codecs

import java.time.YearMonth

/** A value substituted into a message placeholder. The point of the variants is that the RENDERER —
  * which knows the locale — decides how each one looks: an `Instant` becomes `20/08/2026 às 14:00`
  * in pt-BR and `Aug 20, 2026 at 2:00 PM` in English from the same persisted value. A pre-formatted
  * `String` would freeze one locale's presentation into the event log.
  */
sealed trait Arg extends Product, Serializable

/** What an app may pass as a message argument. The plain types are the ergonomic path
  * (`t(Copy.greeting, "name" -> customer.name)`); wrap in an [[Arg]] when the default mapping is
  * not what you mean (a `Long` that counts things is `Arg.Count`, money is `Arg.Money`).
  */
type ArgValue =
  String | Int | Long | Double | BigDecimal | java.time.Instant | java.time.LocalDate | Arg

object Arg:
  /** Data shown verbatim in every language: a name, an identifier, a code. Building one from
    * [[marcel.i18n.Translated]] text is a compile error.
    */
  final case class Text private (value: String) extends Arg

  object Text:
    inline def apply(inline value: String): Text = ${ MessageMacro.textArgImpl('value) }

    private[marcel] def checked(value: String): Text = new Text(value)

  // A catalog key from persisted messages: decoded and rendered, never built.
  private[marcel] final case class Translated(source: String) extends Arg
  final case class Count(value: Long) extends Arg
  final case class Number(value: BigDecimal) extends Arg
  final case class Instant(value: java.time.Instant) extends Arg
  final case class Date(value: java.time.LocalDate) extends Arg

  /** A calendar month, read in the reader's language: `novembro de 2026`, `November 2026`. */
  final case class Month(value: YearMonth, format: DateFormat[YearMonth]) extends Arg

  final case class Money(cents: Long, currency: String) extends Arg

  /** A value for a [[TypedCopy]] placeholder with a format other than the one the placeholder
    * declares: `Copy.reviewMonth(Arg(month, DateFormat.ShortMonthYear))`. The format must apply to
    * the value's type.
    */
  final case class Formatted[A] private[i18n] (value: A, format: DateFormat[A])

  def apply[A](value: A, format: DateFormat[A]): Formatted[A] = Formatted(value, format)

  /** The default mapping from a plain Scala value to an [[Arg]]. Numbers all become [[Arg.Number]]:
    * a bare `Long` says nothing about whether it counts things or measures them, and [[Arg.Count]]
    * is what the plural machinery injects for `{n}` anyway. Translated text is a compile error.
    */
  inline def from(inline value: ArgValue): Arg = ${ MessageMacro.fromArgImpl('value) }

  private[marcel] def fromData(value: ArgValue): Arg = value match
    case arg: Arg => arg
    case text: String => Arg.Text.checked(text)
    case int: Int => Arg.Number(BigDecimal(int))
    case long: Long => Arg.Number(BigDecimal(long))
    case double: Double => Arg.Number(BigDecimal(double))
    case decimal: BigDecimal => Arg.Number(decimal)
    case instant: java.time.Instant => Arg.Instant(instant)
    case date: java.time.LocalDate => Arg.Date(date)

  /** Hand-written, tagged by `kind`: the shape is persisted (an `OperationError`'s message rides
    * the event log) and read by the Studio, so it must stay explicit rather than follow whatever
    * circe's sum derivation happens to emit.
    */
  given Codec[Arg] = Codec.from(
    (cursor: HCursor) =>
      cursor.get[String]("kind").flatMap {
        case "text" =>
          cursor.get[Option[String]]("monthFormat").flatMap {
            case None => cursor.get[String]("value").map(Arg.Text.checked)
            case Some(formatName) =>
              for
                value <- cursor.get[YearMonth]("value")
                format <- DateFormat
                  .monthFromWireName(formatName)
                  .toRight(DecodingFailure(s"unknown month format: '$formatName'", cursor.history))
              yield Arg.Month(value, format)
          }
        case "translated" => cursor.get[String]("value").map(Arg.Translated(_))
        case "count" => cursor.get[Long]("value").map(Arg.Count(_))
        case "number" => cursor.get[BigDecimal]("value").map(Arg.Number(_))
        case "instant" =>
          cursor
            .get[Long]("value")
            .map(millis => Arg.Instant(java.time.Instant.ofEpochMilli(millis)))
        case "date" =>
          cursor
            .get[String]("value")
            .flatMap(raw =>
              scala.util
                .Try(java.time.LocalDate.parse(raw))
                .toEither
                .left
                .map(_ => DecodingFailure(s"invalid ISO date: '$raw'", cursor.history))
            )
            .map(Arg.Date(_))
        case "money" =>
          for
            cents <- cursor.get[Long]("cents")
            currency <- cursor.get[String]("currency")
          yield Arg.Money(cents, currency)
        case other => Left(DecodingFailure(s"unknown Arg kind: '$other'", cursor.history))
      },
    {
      case Arg.Text(value) => Json.obj("kind" -> "text".asJson, "value" -> value.asJson)
      case Arg.Translated(source) =>
        Json.obj("kind" -> "translated".asJson, "value" -> source.asJson)
      case Arg.Count(value) => Json.obj("kind" -> "count".asJson, "value" -> value.asJson)
      case Arg.Number(value) => Json.obj("kind" -> "number".asJson, "value" -> value.asJson)
      case Arg.Instant(value) =>
        Json.obj("kind" -> "instant".asJson, "value" -> value.toEpochMilli.asJson)
      case Arg.Date(value) => Json.obj("kind" -> "date".asJson, "value" -> value.toString.asJson)
      case Arg.Month(value, format) =>
        // A restored older runtime reads the month as ISO text.
        Json.obj(
          "kind" -> "text".asJson,
          "value" -> value.asJson,
          "monthFormat" -> format.wireName.asJson
        )
      case Arg.Money(cents, currency) =>
        Json.obj(
          "kind" -> "money".asJson,
          "cents" -> cents.asJson,
          "currency" -> currency.asJson
        )
    }
  )

/** A user-visible message as a VALUE: the English source text plus the arguments to substitute into
  * it. Locale-independent, so it can be persisted, put on the wire, and rendered by whoever knows
  * the reader's language ([[Messages]]).
  *
  * `context` disambiguates a source string that means two things ("Open" the verb vs "Open" the
  * status); it becomes part of the catalog key (`verb|Open`).
  *
  * Code builds a message only from a [[CopyDefinition]], so the `definitions` lists hold every
  * authored sentence. A refusal codec may also decode a bare string as source-only text.
  */
sealed trait Message:
  def args: Map[String, Arg]
  def context: Option[String]

  /** The catalog key this message looks up: the source text, prefixed with `<context>|` when the
    * message declares one. A plural is keyed by its `one` form.
    */
  def key: String

object Message:
  final case class Text private[i18n] (
      source: String,
      args: Map[String, Arg] = Map.empty,
      context: Option[String] = None
  ) extends Message:
    def key: String = CopyKey.text(source, context)

  final case class Plural private[i18n] (
      count: Long,
      one: String,
      other: String,
      args: Map[String, Arg] = Map.empty,
      context: Option[String] = None
  ) extends Message:
    def key: String = CopyKey.text(one, context)

  /** `Message(Copy.slotTaken, "time" -> Arg.Instant(startAt))` — the everyday constructor.
    *
    * The definition carries the English source, the context and the placeholder NAMES; the compiler
    * checks that the arguments supplied are exactly those names, once each. There is deliberately
    * no overload taking a source string: a sentence the manifest does not know is a sentence
    * nothing can translate.
    */
  inline def apply[Names <: Tuple](
      inline definition: CopyText[Names],
      inline args: (String, ArgValue)*
  ): Message = ${ MessageMacro.messageImpl[Names]('definition, 'args) }

  /** A count-dependent message. `{n}` is always available as a placeholder — the renderer merges
    * the count in — so the definition's forms read as `"{n} booking"` / `"{n} bookings"`.
    */
  inline def plural[Names <: Tuple](
      count: Long,
      inline definition: CopyPlural[Names],
      inline args: (String, ArgValue)*
  ): Message = ${ MessageMacro.pluralMessageImpl[Names]('count, 'definition, 'args) }

  /** The deferred path: arguments captured through `definition.args(...)` at a point where the
    * message itself cannot be built yet (a custom validation code's `{max}`). Already checked at
    * that capture, so this is an ordinary function.
    */
  def apply[Names <: Tuple](definition: CopyText[Names], args: CopyArgs[Names]): Message =
    Text(definition.source, args.values, definition.context)

  /** What the macros above expand to, once they have checked the arguments name by name.
    *
    * `private[marcel]` and still reachable from a generated app: a quoted expression is TYPED where
    * the macro is defined and spliced already typed, so the expansion may name a member the app's
    * own package could not. That is the whole point — an app must not be able to hand this an
    * argument map it assembled itself, since the map is exactly what the compile-time check is
    * about.
    */
  private[marcel] def fromChecked[Names <: Tuple](
      definition: CopyText[Names],
      args: Map[String, Arg]
  ): Message = Text(definition.source, args, definition.context)

  private[marcel] def pluralFromChecked[Names <: Tuple](
      count: Long,
      definition: CopyPlural[Names],
      args: Map[String, Arg]
  ): Message = Plural(count, definition.one, definition.other, args, definition.context)

  /** Decodes a message field, reading a bare string as source-only text. */
  private[marcel] def decodeStoredField(field: ACursor)(using
      Codecs.BareMessageAccess
  ): Decoder.Result[Message] =
    field.as[Message].orElse(field.as[String].map(Text(_)))

  /** The values half of a checked call, mapped to [[Arg]]s. Framework-internal for the same reason
    * as [[fromChecked]]: the pairs it is given have been matched against a definition's
    * placeholders, and nothing else may claim they were.
    */
  private[marcel] def argMap(args: Seq[(String, ArgValue)]): Map[String, Arg] =
    args.iterator.map((name, value) => name -> Arg.fromData(value)).toMap

  given Codec[Message] = Codec.from(
    (cursor: HCursor) =>
      cursor.get[String]("kind").flatMap {
        case "text" =>
          for
            source <- cursor.get[String]("source")
            args <- cursor.getOrElse[Map[String, Arg]]("args")(Map.empty)
            context <- cursor.get[Option[String]]("context")
          yield Message.Text(source, args, context)
        case "plural" =>
          for
            count <- cursor.get[Long]("count")
            one <- cursor.get[String]("one")
            other <- cursor.get[String]("other")
            args <- cursor.getOrElse[Map[String, Arg]]("args")(Map.empty)
            context <- cursor.get[Option[String]]("context")
          yield Message.Plural(count, one, other, args, context)
        case other => Left(DecodingFailure(s"unknown Message kind: '$other'", cursor.history))
      },
    {
      case Message.Text(source, args, context) =>
        Json
          .obj("kind" -> "text".asJson, "source" -> source.asJson)
          .deepMerge(argsJson(args))
          .deepMerge(contextJson(context))
      case Message.Plural(count, one, other, args, context) =>
        Json
          .obj(
            "kind" -> "plural".asJson,
            "count" -> count.asJson,
            "one" -> one.asJson,
            "other" -> other.asJson
          )
          .deepMerge(argsJson(args))
          .deepMerge(contextJson(context))
    }
  )

  // Absent rather than empty/null: the common message has no args and no context, and this shape
  // ends up in the event log for every rejected command.
  private def argsJson(args: Map[String, Arg]): Json =
    if args.isEmpty then Json.obj() else Json.obj("args" -> args.asJson)

  private def contextJson(context: Option[String]): Json =
    context.fold(Json.obj())(value => Json.obj("context" -> value.asJson))
