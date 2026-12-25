package marcel.test

import io.circe.Json
import java.time.{Instant, LocalDate, LocalTime}
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.forms.*
import marcel.schema.*
import marcel.values.*
import marcel.i18n.Locale
import munit.FunSuite

class FormValueSpec extends FunSuite:
  enum Status derives EnumCodec:
    case Draft, Published

  final case class Values(
      title: NonEmptyString,
      count: Int,
      total: Long,
      ratio: Double,
      isActive: Boolean,
      date: LocalDate,
      at: Instant,
      time: LocalTime,
      payload: Json,
      optionalPayload: Option[Json],
      status: Status,
      owner: RefTo[User],
      price: MoneyCents["BRL"],
      discount: Option[MoneyCents["BRL"]]
  ) derives MarcelCodec

  test("typed field values format through their owning scalar rules and parse back"):
    val payload = Json.obj("value" -> Json.fromString("hello"))
    val filled = FormHandle[Values](Locale.PtBr)
      .setValue(_.title, NonEmptyString.unsafe("Example"))
      .setValue(_.count, 7)
      .setValue(_.total, 123456789L)
      .setValue(_.ratio, 2.5)
      .setValue(_.isActive, true)
      .setValue(_.date, LocalDate.of(2026, 10, 29))
      .setValue(_.at, Instant.ofEpochMilli(1793289600000L))
      .setValue(_.time, LocalTime.of(9, 30))
      .setValue(_.payload, payload)
      .setValue(_.optionalPayload, None)
      .setValue(_.status, Status.Published)
      .setValue(_.owner, RefTo[User]("u1"))
      .setValue(_.price, MoneyCents.unsafe["BRL"](1990L))
      .setValue(_.discount, Some(MoneyCents.unsafe["BRL"](250L)))
    assertEquals(
      filled.edits,
      Map(
        "title" -> "Example",
        "count" -> "7",
        "total" -> "123456789",
        "ratio" -> "2.5",
        "isActive" -> "true",
        "date" -> "2026-10-29",
        "at" -> "2026-10-29T13:00",
        "time" -> "09:30",
        "payload" -> "{\"value\":\"hello\"}",
        "optionalPayload" -> "",
        "status" -> "Published",
        "owner" -> "u1",
        "price" -> "19,90",
        "discount" -> "2,50"
      )
    )
    assertEquals(
      filled.parse,
      Right(
        Values(
          NonEmptyString.unsafe("Example"),
          7,
          123456789L,
          2.5,
          true,
          LocalDate.of(2026, 10, 29),
          Instant.ofEpochMilli(1793289600000L),
          LocalTime.of(9, 30),
          payload,
          None,
          Status.Published,
          RefTo[User]("u1"),
          MoneyCents.unsafe["BRL"](1990L),
          Some(MoneyCents.unsafe["BRL"](250L))
        )
      )
    )
    assertEquals(filled.setValue(_.discount, None).valueOf(_.discount), "")

  test("JSON string and null stay JSON, independently of optional absence"):
    val form = FormHandle[Values](Locale.En)
      .setValue(_.payload, Json.fromString("hello"))
      .setValue(_.optionalPayload, Some(Json.Null))
    assertEquals(form.valueOf(_.payload), "\"hello\"")
    assertEquals(form.valueOf(_.optionalPayload), "null")
    assertEquals(form.setValue(_.optionalPayload, None).valueOf(_.optionalPayload), "")
    assertEquals(form.setValue(_.payload, Json.Null).valueOf(_.payload), "null")

  test("typed money and explicit editing text have different units"):
    val path = FormPath[Values, MoneyCents["BRL"]]("price")
    val form = FormHandle[Values](Locale.PtBr).setValue(path, MoneyCents.unsafe["BRL"](1990L))
    assertEquals(form.valueOf(path), "19,90")
    assertEquals(form.setDraft(path, "1990").valueOf(path), "1990")
    assertEquals(
      FormHandle[Values](Locale.En).setValue(path, MoneyCents.unsafe["BRL"](1990L)).valueOf(path),
      "19.90"
    )
    assertEquals(form.setDraft(_.price, "19.90").valueOf(path), "19.90")
    assertEquals(form.setDraft("price", " 19, ").valueOf(path), " 19, ")

  test("field formatter directly preserves scalar and optional semantics"):
    assertEquals(
      summon[FormField[MoneyCents["BRL"]]].draft(MoneyCents.unsafe["BRL"](1990L), Locale.PtBr),
      FieldDraft.Text("19,90")
    )
    assertEquals(
      summon[FormField[Option[Json]]].draft(Some(Json.Null), Locale.En),
      FieldDraft.Text("null")
    )
    assertEquals(summon[FormField[Option[Json]]].draft(None, Locale.En), FieldDraft.Text(""))
    assertEquals(
      summon[FormField[Instant]].draft(Instant.ofEpochMilli(1793289600000L), Locale.PtBr),
      FieldDraft.Text("2026-10-29T13:00")
    )

  test("typed selector setter rejects raw money text and cents"):
    assert(scala.compiletime.testing.typeChecks("""
      import marcel.codec.*
      import marcel.schema.*
      import marcel.values.*
      import marcel.i18n.Locale
      final case class Price(price: MoneyCents["BRL"]) derives MarcelCodec
      FormHandle[Price](Locale.PtBr).setValue(_.price, MoneyCents.unsafe["BRL"](1990L))
    """))
    val text = scala.compiletime.testing.typeCheckErrors("""
      import marcel.codec.*
      import marcel.schema.*
      import marcel.values.*
      import marcel.i18n.Locale
      final case class Price(price: MoneyCents["BRL"]) derives MarcelCodec
      FormHandle[Price](Locale.PtBr).setValue(_.price, "1990")
    """)
    val cents = scala.compiletime.testing.typeCheckErrors("""
      import marcel.codec.*
      import marcel.schema.*
      import marcel.values.*
      import marcel.i18n.Locale
      final case class Price(price: MoneyCents["BRL"]) derives MarcelCodec
      FormHandle[Price](Locale.PtBr).setValue(_.price, 1990L)
    """)
    assert(text.nonEmpty)
    assert(cents.nonEmpty)

  test("typed path and optional setters reject raw money values without widening"):
    assert(scala.compiletime.testing.typeChecks("""
      import marcel.codec.*
      import marcel.schema.*
      import marcel.values.*
      import marcel.i18n.Locale
      final case class Price(price: MoneyCents["BRL"]) derives MarcelCodec
      FormHandle[Price](Locale.PtBr)
        .setValue(FormPath[Price,MoneyCents["BRL"]]("price"), MoneyCents.unsafe["BRL"](1990L))
    """))
    assert(scala.compiletime.testing.typeChecks("""
      import marcel.codec.*
      import marcel.schema.*
      import marcel.values.*
      import marcel.i18n.Locale
      final case class Price(price: Option[MoneyCents["BRL"]]) derives MarcelCodec
      FormHandle[Price](Locale.PtBr).setValue(_.price, Some(MoneyCents.unsafe["BRL"](1990L)))
    """))
    val path = scala.compiletime.testing.typeCheckErrors("""
      import marcel.codec.*
      import marcel.schema.*
      import marcel.values.*
      import marcel.i18n.Locale
      final case class Price(price: MoneyCents["BRL"]) derives MarcelCodec
      FormHandle[Price](Locale.PtBr).setValue(FormPath[Price,MoneyCents["BRL"]]("price"), 1990L)
    """)
    val optional = scala.compiletime.testing.typeCheckErrors("""
      import marcel.codec.*
      import marcel.schema.*
      import marcel.values.*
      import marcel.i18n.Locale
      final case class Price(price: Option[MoneyCents["BRL"]]) derives MarcelCodec
      FormHandle[Price](Locale.PtBr).setValue(_.price, Some("1990"))
    """)
    assert(path.nonEmpty)
    assert(optional.nonEmpty)

  test("the ambiguous legacy setter has been removed"):
    assert(scala.compiletime.testing.typeChecks("""
      import marcel.codec.*
      import marcel.schema.*
      import marcel.values.*
      import marcel.i18n.Locale
      final case class Price(price: MoneyCents["BRL"]) derives MarcelCodec
      FormHandle[Price](Locale.PtBr).setDraft(_.price, "1990")
    """))
    val oldSet = scala.compiletime.testing.typeCheckErrors("""
      import marcel.codec.*
      import marcel.schema.*
      import marcel.values.*
      import marcel.i18n.Locale
      final case class Price(price: MoneyCents["BRL"]) derives MarcelCodec
      FormHandle[Price](Locale.PtBr).set(_.price, "1990")
    """)
    assert(oldSet.nonEmpty)

  test("typed money fields reject the wrong currency and unwrapped optional values"):
    assert(scala.compiletime.testing.typeChecks("""
      import marcel.codec.*
      import marcel.schema.*
      import marcel.values.*
      import marcel.i18n.Locale
      final case class Price(price: MoneyCents["BRL"]) derives MarcelCodec
      FormHandle[Price](Locale.PtBr).setValue(_.price, MoneyCents.unsafe["BRL"](1990L))
    """))
    assert(scala.compiletime.testing.typeChecks("""
      import marcel.codec.*
      import marcel.schema.*
      import marcel.values.*
      import marcel.i18n.Locale
      final case class Price(price: Option[MoneyCents["BRL"]]) derives MarcelCodec
      val path = FormPath[Price, Option[MoneyCents["BRL"]]]("price")
      FormHandle[Price](Locale.PtBr).setValue(path, Some(MoneyCents.unsafe["BRL"](1990L)))
    """))
    val wrongCurrency = scala.compiletime.testing.typeCheckErrors("""
      import marcel.codec.*
      import marcel.schema.*
      import marcel.values.*
      import marcel.i18n.Locale
      final case class Price(price: MoneyCents["BRL"]) derives MarcelCodec
      FormHandle[Price](Locale.PtBr).setValue(_.price, MoneyCents.unsafe["USD"](1990L))
    """)
    val optionalPath = scala.compiletime.testing.typeCheckErrors("""
      import marcel.codec.*
      import marcel.schema.*
      import marcel.values.*
      import marcel.i18n.Locale
      final case class Price(price: Option[MoneyCents["BRL"]]) derives MarcelCodec
      val path = FormPath[Price, Option[MoneyCents["BRL"]]]("price")
      FormHandle[Price](Locale.PtBr).setValue(path, "1990")
    """)
    val optionalCurrency = scala.compiletime.testing.typeCheckErrors("""
      import marcel.codec.*
      import marcel.schema.*
      import marcel.values.*
      import marcel.i18n.Locale
      final case class Price(price: Option[MoneyCents["BRL"]]) derives MarcelCodec
      val path = FormPath[Price, Option[MoneyCents["BRL"]]]("price")
      FormHandle[Price](Locale.PtBr).setValue(path, Some(MoneyCents.unsafe["USD"](1990L)))
    """)
    assert(wrongCurrency.nonEmpty)
    assert(optionalPath.nonEmpty)
    assert(optionalCurrency.nonEmpty)
