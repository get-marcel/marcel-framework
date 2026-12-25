package marcel.test

import marcel.codec.*
import marcel.core.*
import marcel.forms.*
import marcel.policy.*
import marcel.read.*
import marcel.values.*
import marcel.page.*
import marcel.effects.Clock
import marcel.i18n.{I18n, Messages}
import marcel.ui.{FormUi, Input}
import munit.FunSuite
import tyrian.render

class HexColorFormSpec extends FunSuite:
  final case class Colors(required: HexColor, optional: Option[HexColor]) derives MarcelCodec
  object Save extends CommandSpec[Any, Unit, Colors, Unit]:
    def access: AccessRule[Any, Unit, Colors, Unit] = AccessRule.public[Any, Colors]
    def validate(args: Colors, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: Colors, db: TypedDb[Any]): List[EventDraft] = Nil

  override def beforeEach(context: BeforeEach): Unit = I18n.install(Messages.source)

  private def submit(form: CommandFormHandle[Any, Unit, Colors], isAuthorized: Boolean) =
    if isAuthorized then form.submit(None, TypedDb.detached[Any](Map.empty), ()) else form.submit

  test("both submit gates reject current malformed required and optional color drafts"):
    List(false, true).foreach { isAuthorized =>
      val initial: CommandFormHandle[Any, Unit, Colors] = Save.form
      val (missing, missingEffect) = submit(initial, isAuthorized)
      assertEquals(missing.errorsOf(_.required).map(_.code.value), List("REQUIRED_FIELD_MISSING"))
      assertEquals(missingEffect, PageEffect.None)
      val valid = initial.setValue(_.required, HexColor.unsafe("#000000"))
      val (invalid, effect) =
        submit(valid.setInput(_.optional, Input.Observation("red")), isAuthorized)
      assertEquals(invalid.errorsOf(_.optional).map(_.code.value), List("INVALID_HEX_COLOR"))
      assertEquals(effect, PageEffect.None)
      val corrected = invalid.setInput(_.optional, Input.Observation("#AABBCC"))
      val (_, correctedEffect) = submit(corrected, isAuthorized)
      correctedEffect match
        case PageEffect.Command(_, args: Colors, _) =>
          assertEquals(
            (args.required.value, args.optional.map(_.value)),
            ("#000000", Some("#aabbcc"))
          )
        case other => fail(s"Expected exact typed colors, got $other")
      val (_, emptyOptionalEffect) = submit(corrected.setValue(_.optional, None), isAuthorized)
      emptyOptionalEffect match
        case PageEffect.Command(_, args: Colors, _) => assertEquals(args.optional, None)
        case other => fail(s"Expected absent optional color, got $other")
    }

  test("generic TEXT binding exposes field identity and specific recoverable color feedback"):
    val initial: CommandFormHandle[Any, Unit, Colors] = Save.form
    val invalid = initial.setInput(_.required, Input.Observation("#12")).validate
    val control = render(
      FormUi.input(invalid, _.required, elemId = "color", onInput = identity[Input.Observation])
    )
    val feedback =
      render(FormUi.fieldErrors[Unit, Colors, HexColor](invalid, _.required, elemId = "color"))
    assert(control.contains("aria-invalid"))
    assert(control.contains("color-error"))
    assert(feedback.contains("Choose a valid color"))
    assertEquals(invalid.errorsOf(_.required).map(_.code.value), List("INVALID_HEX_COLOR"))
