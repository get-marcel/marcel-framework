package marcel.i18n

import cats.data.NonEmptyList
import marcel.core.EnumName

import scala.compiletime.{constValue, erasedValue, summonInline}
import scala.deriving.Mirror

/** How an app declares the English it says. One file, `shared/Copy.scala`, cross-compiled:
  *
  * {{{
  * package app
  *
  * import java.time.YearMonth
  * import marcel.i18n.*
  *
  * object Copy:
  *   val signIn = copy("Sign in")
  *   val greeting = copy("Hello, {name}!")
  *   val reviewMonth = copy("Review: {period}", "period" -> param[YearMonth](DateFormat.MonthYear))
  *   val bookingCount = plural(one = "{n} booking", other = "{n} bookings")
  *   val openAction = copy("Open", context = "verb")
  *
  *   given bookingStatus: EnumCopy[BookingStatus] = enumCopy[BookingStatus]
  *
  *   // Always the final declaration in this object.
  *   val definitions = CopyCatalog.complete[Schema](
  *     signIn,
  *     greeting,
  *     reviewMonth,
  *     bookingCount,
  *     openAction,
  *     bookingStatus
  *   )
  * }}}
  *
  * The entry points are `transparent inline` because the definition's TYPE is what carries its
  * placeholder names and its catalog key — that is how `t(Copy.greeting, "name" -> …)` can be
  * checked argument by argument, and how the final manifest can reject two sentences that would
  * land on one catalog entry.
  */

/** A user-visible English sentence. `{name}` marks a value the call site supplies. */
transparent inline def copy(inline source: String): CopyText[?] =
  ${ CopyMacro.copyImpl('source, '{ None }) }

/** The same, with a context that disambiguates a source string meaning two things — "Open" the verb
  * versus "Open" the status. The context becomes part of the catalog key (`verb|Open`), so the two
  * are translated apart.
  */
transparent inline def copy(inline source: String, inline context: String): CopyText[?] =
  ${ CopyMacro.copyImpl('source, '{ Some[String](context) }) }

/** A sentence whose placeholders are typed and filled by position, in the order declared here:
  * `copy("Review {subject} in {period}", "subject" -> param[String], "period" ->
  * param[YearMonth](DateFormat.MonthYear))` is called as `Copy.subjectReview(subject, month)`.
  * Every placeholder is declared exactly once; see [[TypedCopy]].
  */
transparent inline def copy(
    inline source: String,
    inline first: (String, CopyParam[?]),
    inline rest: (String, CopyParam[?])*
): TypedCopy[?] =
  ${ CopyMacro.typedCopyImpl('source, 'first, 'rest) }

/** A count-dependent sentence. `{n}` is the count and is injected by the renderer, so it is never
  * an argument; every other placeholder must appear in both forms.
  */
transparent inline def plural(inline one: String, inline other: String): CopyPlural[?] =
  ${ CopyMacro.pluralImpl('one, 'other, '{ None }) }

transparent inline def plural(
    inline one: String,
    inline other: String,
    inline context: String
): CopyPlural[?] =
  ${ CopyMacro.pluralImpl('one, 'other, '{ Some[String](context) }) }

/** A compile error, naming `user`, unless `definition` is a field of `app.Copy` (or of the
  * framework's own copy manifest).
  */
inline def requireManifestField[E](inline definition: EnumCopy[E], inline user: String): Unit =
  ${ CopyMacro.requireManifestFieldImpl[E]('definition, 'user) }

/** English labels for an enum, defaulting to its humanised case names. Declare it as a `given` in
  * `Copy` so `t(booking.status)` and `Select.forEnum[BookingStatus]` find it, and override the
  * cases whose English is not just the case name with [[withLabels]].
  */
inline def enumCopy[E <: scala.reflect.Enum](using mirror: Mirror.SumOf[E]): EnumCopy[E] =
  EnumCopy.of[E](
    EnumName(constValue[mirror.MirroredLabel]),
    nonEmptyEnumCases[mirror.MirroredElemTypes, E],
    _.toString,
    value => EnumCopy.humanise(value.toString)
  )

extension [E](definition: EnumCopy[E])
  /** Replace the humanised default for some cases. Cases not mentioned keep their default, and the
    * label written here is exactly what the translator is shown and what English falls back to.
    */
  inline def withLabels(inline overrides: (E, String)*): EnumCopy[E] =
    ${ CopyMacro.withLabelsImpl[E]('definition, 'overrides) }

extension [Names <: Tuple](definition: CopyText[Names])
  /** Arguments captured now, rendered later — the deferred path for APIs like a custom validation
    * code, whose `{max}` is only known when the rule runs. Checked against the definition's
    * placeholders exactly like `t` and `Message` are.
    */
  inline def args(inline pairs: (String, ArgValue)*): CopyArgs[Names] =
    ${ CopyMacro.argsImpl[Names]('pairs) }

private inline def nonEmptyEnumCases[T <: Tuple, E]: NonEmptyList[E] =
  inline erasedValue[T] match
    case _: (head *: tail) =>
      NonEmptyList(summonInline[ValueOf[head]].value.asInstanceOf[E], summonEnumCases[tail, E])

private inline def summonEnumCases[T <: Tuple, E]: List[E] =
  inline erasedValue[T] match
    case _: EmptyTuple => Nil
    case _: (head *: tail) =>
      summonInline[ValueOf[head]].value.asInstanceOf[E] :: summonEnumCases[tail, E]
