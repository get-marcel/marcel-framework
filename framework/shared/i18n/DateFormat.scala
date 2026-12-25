package marcel.i18n

import java.time.{LocalDate, YearMonth}

/** How a calendar value reads inside a sentence. `A` is the value types the format applies to, so
  * `param[YearMonth](DateFormat.Date)` and `Arg(month, DateFormat.Date)` do not compile: a month
  * has no day to show.
  *
  * | Format           | pt-BR              | en              | Applies to               |
  * |:-----------------|:-------------------|:----------------|:-------------------------|
  * | `Date`           | `20/11/2026`       | `Nov 20, 2026`  | `LocalDate`              |
  * | `MonthYear`      | `novembro de 2026` | `November 2026` | `YearMonth`, `LocalDate` |
  * | `ShortMonthYear` | `nov de 2026`      | `Nov 2026`      | `YearMonth`, `LocalDate` |
  */
enum DateFormat[-A](private[marcel] val wireName: String):
  case Date extends DateFormat[LocalDate]("date")
  case MonthYear extends DateFormat[YearMonth | LocalDate]("monthYear")
  case ShortMonthYear extends DateFormat[YearMonth | LocalDate]("shortMonthYear")

object DateFormat:
  private[marcel] val monthFormats: List[DateFormat[YearMonth]] =
    DateFormat.values.toList.flatMap {
      case Date => None
      case format @ (MonthYear | ShortMonthYear) => Some(format)
    }

  private[i18n] def monthFromWireName(name: String): Option[DateFormat[YearMonth]] =
    monthFormats.find(_.wireName == name)
