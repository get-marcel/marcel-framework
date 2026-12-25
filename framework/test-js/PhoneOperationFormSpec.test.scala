package marcel.test

import io.circe.parser.decode
import marcel.codec.*
import marcel.core.*
import marcel.forms.*
import marcel.policy.*
import marcel.read.*
import marcel.values.*
import marcel.page.*
import marcel.codec.Codecs.given
import marcel.effects.Clock
import marcel.i18n.{Catalog, CatalogEntry, I18n, Locale, Messages}
import marcel.ui.{FormUi, Input}
import munit.FunSuite
import tyrian.render

class PhoneOperationFormSpec extends FunSuite:
  final case class Contact(phone: PhoneNumber, alternatePhone: Option[PhoneNumber])
      derives MarcelCodec

  private object SaveContact extends CommandSpec[Any, Unit, Contact, Unit]:
    def access: AccessRule[Any, Unit, Contact, Unit] = AccessRule.public[Any, Contact]
    def validate(args: Contact, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: Contact, db: TypedDb[Any]): List[EventDraft] = Nil

  private def submit(form: CommandFormHandle[Any, Unit, Contact], isAuthorized: Boolean) =
    if isAuthorized then form.submit(None, TypedDb.detached[Any](Map.empty), ()) else form.submit

  private def arguments(effect: PageEffect[Nothing, Any, Unit]): Contact = effect match
    case PageEffect.Command(_, args: Contact, _) => args
    case other => fail(s"Expected contact command, got $other")

  private def withPortuguese(check: => Unit): Unit =
    val installed = I18n.current
    try
      I18n.install(
        Messages.of(
          Locale.PtBr,
          Catalog(
            Locale.PtBr,
            Map("Enter a valid phone number" -> CatalogEntry.Text("Informe um telefone válido")),
            Map.empty
          )
        )
      )
      check
    finally I18n.install(installed)

  test("both submit routes distinguish required absence, invalid phones and optional absence"):
    List(false, true).foreach { isAuthorized =>
      val initial: CommandFormHandle[Any, Unit, Contact] = SaveContact.form
      val (missing, missingEffect) = submit(initial, isAuthorized)
      assertEquals(missing.errorsOf(_.phone).map(_.code.value), List("REQUIRED_FIELD_MISSING"))
      assertEquals(missingEffect, PageEffect.None)
      val (invalid, invalidEffect) =
        submit(initial.setInput(_.phone, Input.Observation("abc")), isAuthorized)
      assertEquals(invalid.handle.valueOf("phone"), "abc")
      assertEquals(invalid.errorsOf(_.phone).map(_.code.value), List("INVALID_PHONE"))
      assertEquals(invalidEffect, PageEffect.None)
      val valid = invalid.setInput(_.phone, Input.Observation("(11) 98765-4321"))
      val (optionalInvalid, optionalEffect) =
        submit(valid.setInput(_.alternatePhone, Input.Observation("abc")), isAuthorized)
      assertEquals(
        optionalInvalid.errorsOf(_.alternatePhone).map(_.code.value),
        List("INVALID_PHONE")
      )
      assertEquals(optionalEffect, PageEffect.None)
      val corrected = optionalInvalid.setInput(_.alternatePhone, Input.Observation(""))
      val result = arguments(submit(corrected, isAuthorized)._2)
      assertEquals((result.phone.value, result.alternatePhone), ("11987654321", None))
    }

  test("a decoded operation rejection reaches the phone alert and clears after correction"):
    withPortuguese:
      val error = decode[OperationError](
        """{"kind":"field","field":"phone","code":"INVALID_PHONE","message":{"kind":"text","source":"Enter a valid phone number"}}"""
      ).fold(failure => fail(failure.getMessage), identity)
      List(false, true).foreach { isAuthorized =>
        val initial: CommandFormHandle[Any, Unit, Contact] = SaveContact.form
        val ready = initial.setInput(_.phone, Input.Observation("(11) 98765-4321"))
        val (submitted, effect) = submit(ready, isAuthorized)
        val reqId = effect match
          case PageEffect.Command(_, _, Some(value)) => value
          case other => fail(s"Expected tracked command, got $other")
        val rejected = submitted.reject(reqId, List(error))
        assertEquals(rejected.errorsOf(_.phone).map(_.code.value), List("INVALID_PHONE"))
        assertEquals(rejected.handle.valueOf("phone"), "(11) 98765-4321")
        val control = render(
          FormUi.phone(
            rejected,
            _.phone,
            elemId = "contact-phone",
            onInput = identity[Input.Observation]
          )
        )
        val feedback = render(
          FormUi
            .fieldErrors[Unit, Contact, PhoneNumber](rejected, _.phone, elemId = "contact-phone")
        )
        assert(control.contains("type=\"tel\""), control)
        assert(control.contains("aria-invalid=\"true\""), control)
        assert(control.contains("aria-describedby=\"contact-phone-error\""), control)
        assert(feedback.contains("id=\"contact-phone-error\""), feedback)
        assert(feedback.contains("role=\"alert\""), feedback)
        assert(feedback.contains("aria-live=\"assertive\""), feedback)
        assert(feedback.contains("Informe um telefone válido"), feedback)
        val corrected = rejected.setInput(_.phone, Input.Observation("+55 11 99999-0000"))
        assertEquals(corrected.errorsOf(_.phone), Nil)
        val cleanControl = render(
          FormUi.phone(
            corrected,
            _.phone,
            elemId = "contact-phone",
            onInput = identity[Input.Observation]
          )
        )
        assert(!cleanControl.contains("aria-invalid=\"true\""), cleanControl)
        val result = arguments(submit(corrected, isAuthorized)._2)
        assertEquals((result.phone.value, result.alternatePhone), ("+5511999990000", None))
      }
