package marcel.test

import marcel.forms.*
import marcel.native.*
import marcel.values.*
import marcel.i18n.{Arg, Locale}
import munit.FunSuite
import scala.concurrent.duration.{DurationInt, DurationLong, FiniteDuration}

class DurationTextSpec extends FunSuite:
  private def parsed(draft: String, locale: Locale): Either[DurationInputError, Option[Long]] =
    DurationText.parse(draft, locale).map(_.map(_.toMillis))

  test("an amount typed in a unit becomes a draft that parses to whole milliseconds"):
    assertEquals(DurationText.draft("1,5", DurationUnit.Hours), "1,5 hours")
    assertEquals(
      parsed(DurationText.draft("1,5", DurationUnit.Hours), Locale.PtBr),
      Right(Some(5_400_000L))
    )
    assertEquals(parsed("1.5 hours", Locale.En), Right(Some(5_400_000L)))
    assertEquals(parsed("90 minutes", Locale.En), Right(Some(5_400_000L)))
    assertEquals(parsed("2 days", Locale.PtBr), Right(Some(172_800_000L)))
    assertEquals(parsed("0 minutes", Locale.PtBr), Right(Some(0L)))
    assertEquals(parsed(" 0,0001 minutes ", Locale.PtBr), Right(Some(6L)))

  test("blank text is absence, and typing nothing leaves no draft"):
    assertEquals(DurationText.draft("  ", DurationUnit.Minutes), "")
    assertEquals(parsed("", Locale.PtBr), Right(None))
    assertEquals(parsed("   ", Locale.En), Right(None))

  test("malformed, negative and oversized drafts keep their failure"):
    List("abc hours", "1,5,5 hours", "1, hours", ",5 hours", "1.5 hours", "90", "90 weeks")
      .foreach(draft =>
        assertEquals(
          parsed(draft, Locale.PtBr),
          Left(DurationInputError.InvalidFormat(Locale.PtBr)),
          draft
        )
      )
    assertEquals(parsed("-5 minutes", Locale.En), Left(DurationInputError.Negative))
    assertEquals(parsed("200000000 days", Locale.En), Left(DurationInputError.OutOfRange))

  test("a value drafts in the largest unit that holds it whole"):
    assertEquals(DurationText.draft(2.days, Locale.PtBr), "2 days")
    assertEquals(DurationText.draft(90.minutes, Locale.PtBr), "90 minutes")
    assertEquals(DurationText.draft(3.hours, Locale.En), "3 hours")
    assertEquals(DurationText.draft(1500.millis, Locale.PtBr), "0,025 minutes")

  test("an amount counts a value in a unit with the locale's decimal separator"):
    assertEquals(DurationText.amount(90.minutes, DurationUnit.Hours, Locale.PtBr), "1,5")
    assertEquals(DurationText.amount(90.minutes, DurationUnit.Hours, Locale.En), "1.5")
    assertEquals(DurationText.amount(36.hours, DurationUnit.Days, Locale.En), "1.5")
    assertEquals(DurationText.amount(0.millis, DurationUnit.Days, Locale.En), "0")

  test("a ratio that does not terminate shows the decimals that parse back to the same value"):
    List(20.minutes -> "0,3333333", 50.minutes -> "0,8333333", 1.millis -> "0,0000003")
      .foreach { (value, shown) =>
        assertEquals(DurationText.amount(value, DurationUnit.Hours, Locale.PtBr), shown)
        assertEquals(
          parsed(DurationText.draft(shown, DurationUnit.Hours), Locale.PtBr),
          Right(Some(value.toMillis))
        )
      }
    assertEquals(DurationText.amount(1.millis, DurationUnit.Minutes, Locale.En), "0.00002")
    assertEquals(DurationText.shown("20 minutes", DurationUnit.Hours, Locale.En), "0.3333333")

  test("a draft shows as typed in its own unit, converted in another, and raw when malformed"):
    assertEquals(DurationText.shown("1,50 hours", DurationUnit.Hours, Locale.PtBr), "1,50")
    assertEquals(DurationText.shown("90 minutes", DurationUnit.Hours, Locale.PtBr), "1,5")
    assertEquals(DurationText.shown("abc minutes", DurationUnit.Hours, Locale.PtBr), "abc")
    assertEquals(DurationText.shown("90", DurationUnit.Hours, Locale.PtBr), "90")
    assertEquals(DurationText.shown("", DurationUnit.Hours, Locale.PtBr), "")

  test("an invalid draft names an example in the reader's locale"):
    val error = DurationInputError.InvalidFormat(Locale.PtBr).atField("length")
    assertEquals(error.code, ValidationCode.InvalidDuration)
    assertEquals(error.message.args, Map("example" -> Arg.Text("1,5")))
    assertEquals(
      DurationInputError.Negative.atField("length").code,
      ValidationCode.MustBeNonNegative
    )

  test("a FiniteDuration round-trips through its draft"):
    List[FiniteDuration](1.millis, 59.seconds, 90.minutes, 7.days).foreach { value =>
      assertEquals(
        DurationText.parse(DurationText.draft(value, Locale.En), Locale.En),
        Right(Some(value.toMillis.millis)),
        value.toString
      )
    }
