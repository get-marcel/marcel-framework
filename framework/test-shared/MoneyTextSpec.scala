package marcel.test

import io.circe.Decoder
import marcel.codec.*
import marcel.core.*
import marcel.forms.*
import marcel.schema.*
import marcel.values.*
import marcel.i18n.{Arg, Locale}
import munit.FunSuite

class MoneyTextSpec extends FunSuite:
  test("localized amounts produce exact cents with strict grouping"):
    val cases = List(
      ("19,90", Locale.PtBr, 1990L),
      ("19.90", Locale.En, 1990L),
      ("1.234,56", Locale.PtBr, 123456L),
      ("1,234.56", Locale.En, 123456L),
      ("1.234", Locale.PtBr, 123400L),
      ("1990", Locale.PtBr, 199000L),
      ("0", Locale.En, 0L),
      (" 12,3 ", Locale.PtBr, 1230L),
      ("92233720368547758.07", Locale.En, Long.MaxValue)
    )
    cases.foreach { case (raw, locale, cents) =>
      assertEquals(MoneyText.parse["BRL"](raw, locale).map(_.map(_.value)), Right(Some(cents)), raw)
    }
    assertEquals(MoneyText.parse["BRL"]("   ", Locale.PtBr), Right(None))

  test("invalid drafts retain actionable failure instead of absence"):
    List("19.90", "1.23,45", "12,", "１２,３４", "abc", "1.23,456", "1,999,9").foreach { raw =>
      assertEquals(
        MoneyText.parse["BRL"](raw, Locale.PtBr),
        Left(MoneyInputError.InvalidFormat(Locale.PtBr)),
        raw
      )
    }
    assertEquals(MoneyText.parse["BRL"]("-1,00", Locale.PtBr), Left(MoneyInputError.Negative))
    assertEquals(
      MoneyText.parse["BRL"]("1,999", Locale.PtBr),
      Left(MoneyInputError.ExcessPrecision)
    )
    assertEquals(
      MoneyText.parse["USD"]("92233720368547758.08", Locale.En),
      Left(MoneyInputError.OutOfRange)
    )
    assertEquals(
      MoneyText.parse["USD"]("12,34", Locale.En),
      Left(MoneyInputError.InvalidFormat(Locale.En))
    )

  test("format seeds typed cents with correct units in both locales"):
    val money = MoneyCents.unsafe["BRL"](123456L)
    assertEquals(MoneyText.format(money, Locale.PtBr), "1.234,56")
    assertEquals(MoneyText.format(money, Locale.En), "1,234.56")
    assertEquals(MoneyText.format(MoneyCents.unsafe["BRL"](0L), Locale.PtBr), "0,00")

  test("every money failure carries human-readable field validation"):
    val errors = List(
      MoneyInputError.InvalidFormat(Locale.PtBr),
      MoneyInputError.Negative,
      MoneyInputError.ExcessPrecision,
      MoneyInputError.OutOfRange
    ).map(_.atField("price"))
    assertEquals(errors.map(_.field), List.fill(4)("price"))
    assertEquals(
      errors.map(_.code.value),
      List("INVALID_MONEY", "MUST_BE_NON_NEGATIVE", "MONEY_PRECISION", "MONEY_OUT_OF_RANGE")
    )
    assertEquals(errors.head.message.args, Map("example" -> Arg.Text("19,90")))
    assertEquals(
      MoneyInputError.InvalidFormat(Locale.En).atField("price").message.args,
      Map("example" -> Arg.Text("19.90"))
    )

  final case class Price(price: MoneyCents["BRL"], discount: Option[MoneyCents["BRL"]])
      derives MarcelCodec

  test("form validation parses money drafts while optional invalid stays a field error"):
    val form =
      FormHandle[Price](Locale.PtBr).setDraft("price", "19,90").setDraft("discount", "19.90")
    assertEquals(form.parse.left.toOption.get.map(_.code.value), List("INVALID_MONEY"))
    assertEquals(
      form.setDraft("discount", "").parse,
      Right(Price(MoneyCents.unsafe["BRL"](1990L), None))
    )
    assertEquals(
      form.setDraft("price", "").setDraft("discount", "").parse.left.toOption.get.map(_.code.value),
      List("REQUIRED_FIELD_MISSING")
    )

  test("typed initial values and schema money defaults preserve units across reset"):
    val derived = FormSchema.fromProduct[Price]
    val entity = derived.form.entity
    given FormSchema[Price] = new FormSchema.Impl[Price](
      SchemaForm(
        entity.copy(fields =
          entity.fields.updated(
            "price",
            FieldDef.Money(required = true, currency = "BRL", default = Some(1990L))
          )
        )
      ),
      summon[Decoder[Price]],
      MarcelValidator.none[Price]
    )
    val initial = FormHandle[Price](Locale.PtBr)
    assertEquals(initial.valueOf("price"), "19,90")
    assertEquals(initial.parse, Right(Price(MoneyCents.unsafe["BRL"](1990L), None)))
    val edited = initial.setValue(
      FormPath[Price, MoneyCents["BRL"]]("price"),
      MoneyCents.unsafe["BRL"](250L)
    )
    assertEquals(edited.valueOf("price"), "2,50")
    assertEquals(edited.reset.valueOf("price"), "19,90")
    assertEquals(edited.reset.locale, Locale.PtBr)
