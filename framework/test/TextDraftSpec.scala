package marcel.test

import marcel.codec.*
import marcel.core.*
import marcel.forms.*
import marcel.schema.*
import marcel.values.*
import marcel.i18n.Locale
import munit.FunSuite

class TextDraftSpec extends FunSuite:
  final case class Texts(required: String, optional: Option[String], sibling: MinLengthString[3])
      derives MarcelCodec
  final case class Numbers(quantity: Int) derives MarcelCodec

  private def schema(default: Option[String]): FormSchema[Texts] =
    given FormField[String] with
      def fieldDef(isRequired: Boolean): FieldDef = FieldDef.Str(isRequired, default)
      def constraints: List[FieldConstraint] = List(FieldConstraint.MinLength(3))
      def draft(value: String, locale: Locale): FieldDraft = FieldDraft.Text(value)
    FormSchema.product[Texts]

  given FormSchema[Texts] = schema(Some("Seed"))

  test("effective text reads use defaults without materializing raw drafts or parsing siblings"):
    val form = FormHandle[Texts](Locale.En).setDraft(_.sibling, "x")
    assert(form.parse.isLeft)
    assertEquals(form.textDraftOf("required"), "Seed")
    assertEquals(form.textDraftOf("optional"), "Seed")
    assertEquals(form.valueOf("required"), "")
    assertEquals(form.edits, Map("sibling" -> "x"))
    assertEquals(form.defaultDrafts, Map.empty[String, String])

  test("stored empty and invalid text win over a default"):
    val form = FormHandle[Texts](Locale.En).setDraft(_.required, "").setDraft(_.optional, "x")
    assertEquals(form.textDraftOf("required"), "")
    assertEquals(form.textDraftOf("optional"), "x")
    assertEquals(form.edits, Map("required" -> "", "optional" -> "x"))

  test("non-String fields preserve literal raw drafts without parsing"):
    given FormSchema[Numbers] = FormSchema.product[Numbers]
    val form = FormHandle[Numbers](Locale.En)
    assertEquals(form.textDraftOf("quantity"), "")
    assertEquals(form.setDraft(_.quantity, " 12x ").textDraftOf("quantity"), " 12x ")
    assertEquals(form.setDraft(_.quantity, "0012").textDraftOf("quantity"), "0012")
    assertEquals(form.setDraft(_.quantity, "").textDraftOf("quantity"), "")

  test("reset restores configured seeds and missing defaults without making overrides seeds"):
    val seeded = FormHandle[Texts](
      defaultDrafts = Map("required" -> "Initial"),
      locale = Locale.En
    )
    val edited = seeded.setValue(_.required, "Override").setValue(_.optional, Some("Override"))
    assertEquals(edited.textDraftOf("required"), "Override")
    assertEquals(edited.textDraftOf("optional"), "Override")
    val reset = edited.reset.reset
    assertEquals(reset.textDraftOf("required"), "Initial")
    assertEquals(reset.textDraftOf("optional"), "Seed")
    assertEquals(reset.edits, Map.empty[String, String])
    assertEquals(reset.defaultDrafts, Map("required" -> "Initial"))

  test("missing defaults and configured invalid default text are not parsed into absence"):
    val form = FormHandle[Texts](Locale.En)
    assertEquals(form.textDraftOf("required")(using schema(None)), "")
    assertEquals(form.textDraftOf("required")(using schema(Some("x"))), "x")
    assertEquals(form.textDraftOf("optional")(using schema(Some("x"))), "x")
