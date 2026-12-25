package marcel.i18n

/** Text rendered in the reader's language: what `t`, `tn`, [[Messages]] and the weekday and month
  * names of [[LocaleFormat]] return.
  *
  * A subtype of `String`, so it goes wherever text goes (`text(...)`, an attribute). It never goes
  * into a `{placeholder}`, nor does text computed from it: the compiler refuses both there. A
  * placeholder carries data (a name, a number, a date, an amount), and wording that varies by a
  * value is one `copy` per case, picked with `match`.
  *
  * The refusal reads the static type. A value declared as `String` is data to the compiler, even
  * when it came from `t(...)`, so a helper that returns translated text declares `Translated`.
  */
opaque type Translated <: String = String

object Translated:
  private[i18n] def apply(text: String): Translated = text

  private[i18n] inline val PlaceholderAdvice =
    "A placeholder carries data (a name, a number, a date, an amount), never a word: the words " +
      "around it must agree with it, which a word translated on its own cannot do. A date goes in as " +
      "itself (`Arg.Date`, `Arg.Instant`), never as a weekday or month name. Translate the " +
      "sentence whole — declare one copy per case and pick it with `match`:\n" +
      "  comparison match\n" +
      "    case Comparison.Above => t(Copy.temperatureAlertAboveLimit, \"limit\" -> limit)\n" +
      "    case Comparison.Below => t(Copy.temperatureAlertBelowLimit, \"limit\" -> limit)"
