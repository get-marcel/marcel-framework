package marcel.test

import marcel.forms.FormPath
import munit.FunSuite

import scala.compiletime.testing.typeCheckErrors

class FormPathSpec extends FunSuite:

  test("typed form selectors reject unknown fields at compile time"):
    val errors = typeCheckErrors("""
      import marcel.codec.*
      import marcel.schema.*
      import marcel.values.*
      import marcel.i18n.Locale

      final case class AddGuest(email: Email) derives MarcelCodec

      val handle = FormHandle[AddGuest](Locale.En)
      handle.setDraft(_.emial, "ada@example.com")
    """)

    assert(errors.nonEmpty, "expected unknown form field selector to fail compilation")
    val msg = errors.map(_.message).mkString("\n")
    assert(
      msg.contains("emial") || msg.contains("value emial"),
      s"error should mention the unknown field, got: $msg"
    )

  test("typed form selectors reject computed expressions"):
    val errors = typeCheckErrors("""
      import marcel.codec.*
      import marcel.schema.*
      import marcel.values.*
      import marcel.i18n.Locale

      final case class AddGuest(email: Email) derives MarcelCodec

      val handle = FormHandle[AddGuest](Locale.En)
      handle.valueOf(_.email.value)
    """)

    assert(errors.nonEmpty, "expected non-direct form selector to fail compilation")
    val msg = errors.map(_.message).mkString("\n")
    assert(
      msg.contains("Marcel form fields must be selected directly"),
      s"error should explain the accepted selector shape, got: $msg"
    )

  test("field names a case field declared with the selected type"):
    assertEquals(
      FormPath.field((card: FormPathSpec.Card) => card.note),
      FormPath[FormPathSpec.Card, Option[String]]("note")
    )

  test("field rejects a member that is not a case field"):
    val errors = typeCheckErrors("FormPath.field((card: FormPathSpec.Card) => card.summary)")
    assertEquals(errors.map(_.message), List("'summary' is not a field of Card."))

  test("field rejects a type wider than the declared one"):
    val errors = typeCheckErrors("FormPath.field[FormPathSpec.Card, Any](_.title)")
    assertEquals(errors.map(_.message), List("'title' is String, not Any."))

  test("select accepts a widened type"):
    assertEquals(
      FormPath.select[FormPathSpec.Card, Any](_.title),
      FormPath[FormPathSpec.Card, Any]("title")
    )

object FormPathSpec:
  final case class Card(title: String, note: Option[String]):
    def summary: String = title
