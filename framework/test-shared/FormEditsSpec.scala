package marcel.test

import io.circe.Decoder
import java.time.{LocalDate, LocalTime}
import marcel.codec.*
import marcel.core.*
import marcel.forms.*
import marcel.schema.*
import marcel.values.*
import marcel.i18n.Locale
import munit.FunSuite
import IntervalTestSupport.built

class FormEditsSpec extends FunSuite:
  final case class Order(
      quantity: Int,
      rating: Option[Double],
      note: Option[String],
      label: Option[String],
      count: Option[Int],
      stay: Option[DateInterval.Inclusive],
      opening: Option[LocalTime],
      motto: Option[String]
  ) derives MarcelCodec

  private val stay =
    built(DateInterval.Inclusive.of(LocalDate.of(2026, 11, 1), LocalDate.of(2026, 11, 3)))

  private given FormSchema[Order] =
    val derived = FormSchema.fromProduct[Order]
    new FormSchema.Impl[Order](
      SchemaForm(
        derived.form.entity.copy(fields =
          derived.form.entity.fields
            .updated("rating", FieldDef.Num(false, NumberKind.Decimal, Some(2.5)))
            .updated("label", FieldDef.Str(required = false, default = Some("gift")))
            .updated(
              "stay",
              FieldDef.DateInterval(required = false, IntervalEnd.Inclusive, default = Some(stay))
            )
            .updated("opening", FieldDef.Str(required = false, default = Some("09:30:00")))
            .updated("motto", FieldDef.Str(required = false, default = Some(" carpe ")))
        )
      ),
      summon[Decoder[Order]],
      MarcelValidator.none[Order]
    )

  private val fresh = FormHandle[Order](Locale.En)

  private val opening = LocalTime.of(9, 30)

  private val stayDefaults = Map("stay.start" -> "2026-11-01", "stay.last" -> "2026-11-03")

  test("a fresh form shows its defaults without holding an edit"):
    assertEquals(fresh.edits, Map.empty[String, String])
    assertEquals(fresh.defaultDrafts, Map("rating" -> "2.5") ++ stayDefaults)
    assertEquals(fresh.valueOf("rating"), "2.5")
    assertEquals(
      fresh.setValue(_.quantity, 2).parse,
      Right(
        Order(2, Some(2.5), None, Some("gift"), None, Some(stay), Some(opening), Some(" carpe "))
      )
    )

  test("an edit wins over the default and an emptied optional field stays empty"):
    val edited = fresh.setValue(_.quantity, 7).setDraft(_.rating, "").setDraft(_.label, "")
    assertEquals(edited.edits, Map("quantity" -> "7", "rating" -> "", "label" -> ""))
    assertEquals(edited.valueOf("rating"), "")
    assertEquals(
      edited.parse,
      Right(Order(7, None, None, None, None, Some(stay), Some(opening), Some(" carpe ")))
    )

  test("reset drops every edit and keeps the defaults"):
    val reset = fresh.setValue(_.quantity, 7).setDraft(_.rating, "3").reset
    assertEquals(reset.edits, Map.empty[String, String])
    assertEquals(reset.defaultDrafts, Map("rating" -> "2.5") ++ stayDefaults)
    assertEquals(reset.valueOf("quantity"), "")
    assertEquals(reset.valueOf("rating"), "2.5")

  test("an edit that coerces to its default settles back to the default"):
    val settled = fresh.setDraft(_.rating, " 2.50 ").settled("rating")
    assertEquals(settled.edits, Map.empty[String, String])
    assertEquals(settled.valueOf("rating"), "2.5")

  test("an edit equal to a schema default absent from defaults settles"):
    val settled = fresh.setValue(_.quantity, 1).setDraft(_.label, " gift ").settled("label")
    assertEquals(settled.edits, Map("quantity" -> "1"))
    assertEquals(settled.parse.map(_.label), Right(Some("gift")))

  test("a time edit settles against an equal default written with seconds"):
    val settled = fresh.setValue(_.quantity, 1).setDraft(_.opening, "09:30").settled("opening")
    assertEquals(settled.edits, Map("quantity" -> "1"))
    assertEquals(settled.parse.map(_.opening), Right(Some(opening)))

  test("a plain string default keeps its spaces when settling"):
    val trimmed = fresh.setValue(_.quantity, 1).setDraft(_.motto, "carpe").settled("motto")
    assertEquals(trimmed.edits, Map("quantity" -> "1", "motto" -> "carpe"))
    assertEquals(trimmed.parse.map(_.motto), Right(Some("carpe")))

  test("an emptied optional field without a default settles to its absence"):
    val settled = fresh.setValue(_.quantity, 1).setDraft(_.note, "").settled("note")
    assertEquals(settled.edits, Map("quantity" -> "1"))
    assertEquals(settled.parse.map(_.note), Right(None))

  test("an interval settles only when every endpoint parses to its default"):
    val restored = fresh.setDraft("stay.start", "2026-11-01").setDraft("stay.last", "2026-11-03")
    assertEquals(restored.settled("stay").edits, Map.empty[String, String])
    val moved = fresh.setDraft("stay.start", "2026-11-01").setDraft("stay.last", "2026-11-04")
    assertEquals(
      moved.settled("stay").edits,
      Map("stay.start" -> "2026-11-01", "stay.last" -> "2026-11-04")
    )

  test("an edit that differs from its baseline or cannot parse stays after settling"):
    val edited = fresh.setDraft(_.rating, "").setDraft(_.quantity, "").setDraft(_.label, "card")
    val settled = List("rating", "quantity", "label").foldLeft(edited)(_.settled(_))
    assertEquals(settled.edits, Map("rating" -> "", "quantity" -> "", "label" -> "card"))

  test("unreadable native input stays an edit and keeps failing to parse"):
    val unreadable =
      fresh.setValue(_.quantity, 1).setNativeDraft(DraftKey.Whole("count"), "", hasBadInput = true)
    val settled = unreadable.settled("count")
    assertEquals(settled.edits, Map("quantity" -> "1", "count" -> ""))
    assertEquals(
      settled.parse.left.map(_.collect { case ValidationError.Field(field, code, _) =>
        field -> code.value
      }),
      Left(List("count" -> "INVALID_NUMBER"))
    )
