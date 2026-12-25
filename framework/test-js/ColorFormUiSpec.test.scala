package marcel.test

import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.forms.*
import marcel.policy.*
import marcel.read.*
import marcel.rules.*
import marcel.schema.*
import marcel.values.*
import marcel.page.*
import marcel.effects.Clock
import marcel.i18n.{I18n, Locale, Messages}
import marcel.ui.{ColorInput, FormUi}
import munit.FunSuite
import scala.compiletime.testing.typeChecks
import scala.scalajs.js
import snabbdom.{AttrValue, VNode}
import tyrian.runtime.Rendering
import tyrian.{Event as HtmlEvent, *}

class ColorFormUiSpec extends FunSuite:
  final case class Colors(requiredColor: HexColor, optionalColor: Option[HexColor])
      derives MarcelCodec
  object Save extends CommandSpec[Any, Unit, Colors, Unit]:
    def access: AccessRule[Any, Unit, Colors, Unit] = AccessRule.public[Any, Colors]
    def validate(args: Colors, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: Colors, db: TypedDb[Any]): List[EventDraft] = Nil

  final case class Note(value: String) derives MarcelCodec
  object SaveNote extends CommandSpec[Any, Unit, Note, Unit]:
    def access: AccessRule[Any, Unit, Note, Unit] = AccessRule.public[Any, Note]
    def validate(args: Note, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: Note, db: TypedDb[Any]): List[EventDraft] = Nil

  private val black = HexColor.unsafe("#000000")
  private val blue = HexColor.unsafe("#2563eb")
  private val required: FormPath[Colors, HexColor | Option[HexColor]] = FormPath("requiredColor")
  private val optional: FormPath[Colors, HexColor | Option[HexColor]] = FormPath("optionalColor")

  override def beforeEach(context: BeforeEach): Unit = I18n.install(Messages.source)

  private def control(
      form: CommandFormHandle[Any, Unit, Colors],
      field: FormPath[Colors, HexColor | Option[HexColor]]
  )(using FormSchema[Colors]): Html[ColorInput.Event] =
    FormUi.colorPath(form, field, identity).setKey("caller")

  private def attribute(tag: Tag[ColorInput.Event], name: String): Option[String] =
    tag.attributes.collectFirst { case Attribute(`name`, value) => value }

  private def find(
      html: Elem[ColorInput.Event],
      name: String,
      value: String
  ): Option[Tag[ColorInput.Event]] = html match
    case tag: Tag[ColorInput.Event] =>
      if attribute(tag, name).contains(value) then Some(tag)
      else tag.children.iterator.flatMap(child => find(child, name, value)).nextOption()
    case _ => None

  private def event(
      html: Html[ColorInput.Event],
      attributeName: String,
      value: String,
      eventName: String = "click",
      raw: String = ""
  ): ColorInput.Event =
    val tag = find(html, attributeName, value).getOrElse(fail(s"Missing $attributeName=$value"))
    val handler = tag.attributes
      .collectFirst {
        case handler: HtmlEvent[Tyrian.Event, ColorInput.Event] @unchecked
            if handler.name == eventName =>
          handler
      }
      .getOrElse(fail(s"Missing $eventName handler on $value"))
    handler.msg(
      js.Dynamic.literal(target = js.Dynamic.literal(value = raw)).asInstanceOf[Tyrian.Event]
    )

  private def click(html: Html[ColorInput.Event], id: String): ColorInput.Event =
    event(html, "id", id)
  private def choose(html: Html[ColorInput.Event], color: HexColor): ColorInput.Event =
    event(html, "data-color-choice", color.value)
  private def standalone(state: ColorInput.State): Html[ColorInput.Event] =
    ColorInput(state, identity, "color").setKey("caller")
  private def update(
      form: CommandFormHandle[Any, Unit, Colors],
      field: FormPath[Colors, HexColor | Option[HexColor]],
      event: ColorInput.Event
  )(using FormSchema[Colors]) =
    form.updateColorInput(field, event)._1
  private def open(
      form: CommandFormHandle[Any, Unit, Colors],
      field: FormPath[Colors, HexColor | Option[HexColor]]
  )(using FormSchema[Colors]) =
    update(form, field, click(control(form, field), field.name))
  private def submit(form: CommandFormHandle[Any, Unit, Colors], isAuthorized: Boolean)(using
      FormSchema[Colors]
  ) =
    if isAuthorized then form.submit(None, TypedDb.detached[Any](Map.empty), ()) else form.submit
  private def arguments(effect: PageEffect[?, Any, Unit]): Colors = effect match
    case PageEffect.Command(_, args: Colors, _) => args
    case other => fail(s"Expected exact color command, got $other")

  test("non-color forms retain structural equality through both public constructors"):
    val first: CommandFormHandle[Any, Unit, Note] = SaveNote.form
    val second: CommandFormHandle[Any, Unit, Note] = SaveNote.form
    val direct = CommandFormHandle[Any, Unit, Note](SaveNote, FormHandle[Note](I18n.inputLocale))
    assertEquals(first, second)
    assertEquals(first, direct)
    assertEquals(first.setValue(_.value, "Note"), direct.setValue(_.value, "Note"))

  test("direct color construction isolates owners and copies retain their active editor"):
    val schemas = List(summon[FormSchema[Colors]], defaults)
    for schema <- schemas do
      given FormSchema[Colors] = schema
      val first = CommandFormHandle[Any, Unit, Colors](Save, FormHandle[Colors](I18n.inputLocale))
      val second = CommandFormHandle[Any, Unit, Colors](Save, FormHandle[Colors](I18n.inputLocale))
      val openAction = click(control(first, required), "requiredColor")
      val (foreign, foreignEffect) = second.updateColorInput(required, openAction)
      assertEquals(foreign, second)
      assertEquals(foreignEffect, PageEffect.None)
      val opened = first.updateColorInput(required, openAction)._1
      val confirm = click(control(opened, required), "requiredColor-confirm")
      val otherOpened = open(second, required)
      val (unchanged, rejectedEffect) = otherOpened.updateColorInput(required, confirm)
      assertEquals(unchanged, otherOpened)
      assertEquals(rejectedEffect, PageEffect.None)
      val continuing: CommandFormHandle[Any, Unit, Colors] = opened.copy(confirmed = true)
      val (accepted, _) = continuing.updateColorInput(required, confirm)
      assertEquals(
        arguments(accepted.submit._2).requiredColor,
        if schema eq schemas.head then black else blue
      )

  test("standalone factories and replacements distinguish empty invalid and canonical black"):
    val empty = ColorInput.State.initial()
    assertEquals(empty.result, Right(None))
    val invalid = ColorInput.State.fromDraft("#12").validate
    assertEquals(invalid.raw, "#12")
    assertEquals(invalid.result, Left(HexColorError.InvalidFormat))
    assert(standalone(invalid).render.contains("Choose a valid color"))
    assertEquals(invalid.reset(Some(black)).result, Right(Some(black)))
    assertEquals(empty.resetDraft("#AABBCC").result, Right(Some(HexColor.unsafe("#aabbcc"))))
    assertEquals(invalid.reset().raw, "")

  test("explicit confirmation selects black without any native change event"):
    val initial = ColorInput.State.initial()
    val (opened, focus) = initial.updated(click(standalone(initial), "color"))
    assertEquals(opened.result, Right(None))
    assert(focus != Cmd.None)
    val selected = opened.updated(click(standalone(opened), "color-confirm"))._1
    assertEquals(selected.result, Right(Some(black)))
    assertEquals(selected.raw, "#000000")

  test("candidate edits and cancellation preserve the accepted standalone value"):
    val initial = ColorInput.State.initial(Some(black))
    val opened = initial.updated(click(standalone(initial), "color"))._1
    val pending = opened.updated(choose(standalone(opened), blue))._1
    assertEquals(pending.result, Right(Some(black)))
    assert(standalone(pending).render.contains("#2563eb"))
    val cancelled = pending.updated(click(standalone(pending), "color-cancel"))._1
    assertEquals(cancelled.result, Right(Some(black)))
    assert(!standalone(cancelled).render.contains("id=\"color-picker\""))

  test("old sessions and owners cannot edit or focus the current standalone selection"):
    val initial = ColorInput.State.initial()
    val opened = initial.updated(click(standalone(initial), "color"))._1
    val oldChoose = choose(standalone(opened), blue)
    val cancelled = opened.updated(click(standalone(opened), "color-cancel"))._1
    val reopened = cancelled.updated(click(standalone(cancelled), "color"))._1
    for current <- List(
        reopened,
        opened.reset(),
        opened.reset(Some(black)),
        ColorInput.State.initial()
      )
    do
      val (unchanged, effect) = current.updated(oldChoose)
      assertEquals(unchanged, current)
      assertEquals(effect, Cmd.None)
    val chosen = reopened.updated(choose(standalone(reopened), blue))._1
    assertEquals(
      chosen.updated(click(standalone(chosen), "color-confirm"))._1.result,
      Right(Some(blue))
    )

  test("an invalid standalone candidate is visible and cancellation restores absence"):
    val initial = ColorInput.State.initial()
    val opened = initial.updated(click(standalone(initial), "color"))._1
    val pending = opened.updated(event(standalone(opened), "id", "color-native", "input", "#12"))._1
    assertEquals(pending.result, Left(HexColorError.InvalidFormat))
    assertEquals(pending.raw, "")
    val output = standalone(pending).render
    assert(output.contains("#12"), output)
    assert(output.contains("Choose a valid color"), output)
    assert(output.contains("aria-describedby=\"color-status color-error\""), output)
    val cancelled = pending.updated(click(standalone(pending), "color-cancel"))._1
    assertEquals(cancelled.result, Right(None))
    assert(standalone(cancelled.validate).render.contains("No color selected"))

  test("form candidate is staged and confirm reads the current candidate"):
    val initial: CommandFormHandle[Any, Unit, Colors] = Save.form
    val opened = open(initial, required)
    val oldConfirm = click(control(opened, required), "requiredColor-confirm")
    val pending = update(opened, required, choose(control(opened, required), blue))
    assertEquals(pending.edits, Map.empty[String, String])
    assertEquals(pending.submit._2, PageEffect.None)
    val confirmed = pending.updateColorInput(_.requiredColor, oldConfirm)._1
    for isAuthorized <- List(false, true) do
      assertEquals(arguments(submit(confirmed, isAuthorized)._2), Colors(blue, None))

  test("nonempty malformed candidates override missing feedback on both submit routes"):
    for field <- List(required, optional); isAuthorized <- List(false, true) do
      val initial: CommandFormHandle[Any, Unit, Colors] =
        if field == required then Save.form else Save.form.setValue(_.requiredColor, black)
      val opened = open(initial, field)
      val malformed = event(control(opened, field), "id", s"${field.name}-native", "input", "#12")
      val pending = update(opened, field, malformed)
      assertEquals(pending.edits, initial.edits)
      assertEquals(pending.parse.left.map(_.map(_.code.value)), Left(List("INVALID_HEX_COLOR")))
      val (submitted, effect) = submit(pending, isAuthorized)
      assertEquals(effect, PageEffect.None)
      assertEquals(submitted.errorsOf(field).map(_.code.value), List("INVALID_HEX_COLOR"))
      assert(
        FormUi
          .fieldErrorsPath[String, Colors, HexColor | Option[HexColor]](submitted, field)
          .render
          .contains("Choose a valid color")
      )
      val cancelled =
        update(pending, field, click(control(pending, field), s"${field.name}-cancel"))
      assertEquals(cancelled.errorsOf(field), initial.errorsOf(field))
      assertEquals(cancelled.edits, initial.edits)

  test("cancel and unchanged confirmation retain external feedback and confirmed state"):
    val initial: CommandFormHandle[Any, Unit, Colors] = Save.form.setValue(_.requiredColor, black)
    val (sent, effect) = initial.submit
    val request = effect match
      case PageEffect.Command(_, _: Colors, Some(id)) => id
      case other => fail(s"Missing request: $other")
    val feedback = List(
      ValidationError.Field("requiredColor", ValidationCode.fromServer("UNAVAILABLE")),
      ValidationError.Form(ValidationCode.InvalidForm)
    )
    val owner = sent.confirm(request).withErrors(feedback)
    val opened = open(owner, required)
    val pending = update(opened, required, choose(control(opened, required), blue))
    val cancelled =
      update(pending, required, click(control(pending, required), "requiredColor-cancel"))
    val again = open(cancelled, required)
    val unchanged =
      update(again, required, click(control(again, required), "requiredColor-confirm"))
    for current <- List(opened, pending, cancelled, unchanged) do
      assertEquals(current.errorsOf(required), owner.errorsOf(required))
      assertEquals(current.formErrors, owner.formErrors)
      assertEquals(current.edits, owner.edits)
      assert(current.confirmed)

  test("required optional and invalid external drafts reach visible feedback and typed submits"):
    for isAuthorized <- List(false, true) do
      val missing = submit(Save.form, isAuthorized)
      assertEquals(missing._2, PageEffect.None)
      assertEquals(missing._1.errorsOf(required).map(_.code.value), List("REQUIRED_FIELD_MISSING"))
      val valid: CommandFormHandle[Any, Unit, Colors] = Save.form.setValue(_.requiredColor, black)
      assertEquals(arguments(submit(valid, isAuthorized)._2), Colors(black, None))
      val invalid = valid.setDraft(_.optionalColor, "not-a-color")
      val rejected = submit(invalid, isAuthorized)
      assertEquals(rejected._2, PageEffect.None)
      assertEquals(rejected._1.errorsOf(optional).map(_.code.value), List("INVALID_HEX_COLOR"))
      assert(control(rejected._1, optional).render.contains("not-a-color"))
      val opened = open(invalid, optional)
      val corrected =
        update(opened, optional, click(control(opened, optional), "optionalColor-confirm"))
      assertEquals(arguments(submit(corrected, isAuthorized)._2), Colors(black, Some(black)))
      val cleared =
        update(corrected, optional, click(control(corrected, optional), "optionalColor-clear"))
      assertEquals(arguments(submit(cleared, isAuthorized)._2), Colors(black, None))
      val requiredClear =
        update(corrected, required, click(control(corrected, required), "requiredColor-clear"))
      assertEquals(submit(requiredClear, isAuthorized)._2, PageEffect.None)

  test("cross form cross field replacement and coalesced reset callbacks have no effect"):
    val initial: CommandFormHandle[Any, Unit, Colors] = Save.form.setValue(_.requiredColor, black)
    val opened = open(initial, required)
    val oldConfirm = click(control(opened, required), "requiredColor-confirm")
    val replacements = List(
      initial.reset,
      initial.setValue(_.requiredColor, black),
      initial.setValue(_.requiredColor, blue).setValue(_.requiredColor, black),
      initial.reset.setValue(_.requiredColor, blue).reset.setValue(_.requiredColor, black),
      Save.form.setValue(_.requiredColor, black)
    )
    for owner <- replacements do
      val (unchanged, effect) = owner.updateColorInput(required, oldConfirm)
      assertEquals(unchanged, owner)
      assertEquals(effect, PageEffect.None)
    val (wrongField, wrongEffect) = opened.updateColorInput(optional, oldConfirm)
    assertEquals(wrongField, opened)
    assertEquals(wrongEffect, PageEffect.None)
    val siblingChanged = opened.setValue(_.optionalColor, Some(blue))
    val accepted = update(siblingChanged, required, oldConfirm)
    assertEquals(arguments(accepted.submit._2), Colors(black, Some(blue)))

  private def defaults: FormSchema[Colors] =
    given FormField[HexColor] with
      def fieldDef(required: Boolean): FieldDef = FieldDef.Str(required, Some("#2563eb"))
      def constraints: List[FieldConstraint] = List(FieldConstraint.HexColor)
      def draft(value: HexColor, locale: Locale): FieldDraft = FieldDraft.Text(value.value)
    FormSchema.product[Colors]

  test("default only colors display and submit without materializing raw or reset seeds"):
    given FormSchema[Colors] = defaults
    val initial: CommandFormHandle[Any, Unit, Colors] = Save.form
    assertEquals(initial.edits, Map.empty[String, String])
    assertEquals(initial.handle.defaultDrafts, Map.empty[String, String])
    assert(control(initial, required).render.contains("data-color-value=\"#2563eb\""))
    val opened = open(initial, required)
    val unchanged =
      update(opened, required, click(control(opened, required), "requiredColor-confirm"))
    assertEquals(unchanged.edits, initial.edits)
    for isAuthorized <- List(false, true) do
      assertEquals(arguments(submit(unchanged, isAuthorized)._2), Colors(blue, Some(blue)))
    val cleared = initial.setValue(_.optionalColor, Option.empty[HexColor])
    assertEquals(arguments(cleared.submit._2), Colors(blue, None))
    val reset = cleared.setDraft(_.requiredColor, "#12").reset
    assertEquals(reset.edits, Map.empty[String, String])
    assertEquals(arguments(reset.submit._2), Colors(blue, Some(blue)))

  test("draft projection follows form whitespace coercion without rewriting raw or feedback"):
    val color = HexColor.unsafe("#aabbcc")
    val feedback = List(
      ValidationError.Field("requiredColor", ValidationCode.fromServer("UNAVAILABLE")),
      ValidationError.Form(ValidationCode.InvalidForm)
    )
    for raw <- List(" #AABBCC ", "#AABBCC") do
      val initial: CommandFormHandle[Any, Unit, Colors] =
        Save.form.setDraft(_.requiredColor, raw).withErrors(feedback)
      assertEquals(arguments(initial.submit._2), Colors(color, None))
      val output = control(initial, required).render
      assert(output.contains("data-color-value=\"#aabbcc\""), output)
      val opened = open(initial, required)
      val cancelled =
        update(opened, required, click(control(opened, required), "requiredColor-cancel"))
      val reopened = open(cancelled, required)
      val unchanged =
        update(reopened, required, click(control(reopened, required), "requiredColor-confirm"))
      for current <- List(opened, cancelled, unchanged) do
        assertEquals(current.edits, initial.edits)
        assertEquals(current.errorsOf(required), initial.errorsOf(required))
        assertEquals(current.formErrors, initial.formErrors)
    val blank: CommandFormHandle[Any, Unit, Colors] =
      Save.form.setValue(_.requiredColor, black).setDraft(_.optionalColor, " \t")
    assertEquals(arguments(blank.submit._2), Colors(black, None))
    assert(control(blank, optional).render.contains("No color selected"))

  test("pending clear rollback and confirmation replace owners and reject retained actions"):
    val initial: CommandFormHandle[Any, Unit, Colors] =
      Save.form
        .setValue(_.requiredColor, black)
        .setValue(_.optionalColor, Some(blue))
        .clearOnConfirm
    val opened = open(initial, required)
    val oldConfirm = click(control(opened, required), "requiredColor-confirm")
    val (pending, effect) = opened.submit
    val request = effect match
      case PageEffect.Command(_, args: Colors, Some(request)) =>
        assertEquals(args, Colors(black, Some(blue)))
        request
      case other => fail(s"Expected pending typed command, got $other")
    assertEquals(pending.edits, Map.empty[String, String])
    assert(!control(pending, required).render.contains("requiredColor-picker"))
    val stale = ClientReqId.fresh()
    assertEquals(pending.reject(stale, Nil), pending)
    assertEquals(pending.fail(stale), pending)
    assertEquals(pending.confirm(stale), pending)
    for restored <- List(pending.reject(request, Nil), pending.fail(request)) do
      assertEquals(restored.parse, Right(Colors(black, Some(blue))))
      assert(control(restored, required).render.contains("data-color-value=\"#000000\""))
      assert(!control(restored, required).render.contains("requiredColor-picker"))
      val (unchanged, focus) = restored.updateColorInput(required, oldConfirm)
      assertEquals(unchanged, restored)
      assertEquals(focus, PageEffect.None)
    val confirmed = pending.confirm(request)
    assertEquals(confirmed.edits, Map.empty[String, String])
    assert(confirmed.confirmed)
    assertEquals(confirmed.updateColorInput(required, oldConfirm), (confirmed, PageEffect.None))

  test("caller keys preserve internal owner and replacement identity"):
    def nativeNode(html: Html[ColorInput.Event]): VNode.Element =
      def locate(node: VNode.Element): Option[VNode.Element] =
        if node.data.attrs.get("data-slot").contains(AttrValue("color-input")) then Some(node)
        else
          node.children.iterator
            .collect { case child: VNode.Element => child }
            .flatMap(locate)
            .nextOption()
      val root = Rendering.toVNode(
        html,
        (_: ColorInput.Event) => (),
        error => throw new IllegalArgumentException(error.toString)
      )
      root match
        case node: VNode.Element => locate(node).getOrElse(fail("Missing color control"))
        case _ => fail("Missing element")
    val initial: CommandFormHandle[Any, Unit, Colors] = Save.form.setValue(_.requiredColor, black)
    val before = nativeNode(control(initial, required))
    val after = nativeNode(control(initial.setValue(_.requiredColor, black), required))
    assert(before.data.key != after.data.key)
    val differentOwner = nativeNode(control(Save.form.setValue(_.requiredColor, black), required))
    assert(before.data.key != differentOwner.data.key)
    assertEquals(before.sel, after.sel)

  test("disabled readonly and submitting controls retain presentation and have no edit callbacks"):
    val initial: CommandFormHandle[Any, Unit, Colors] = Save.form.setValue(_.requiredColor, black)
    val active = control(initial, required)
    val openEvent = click(active, "requiredColor")
    val disabled =
      FormUi.color[ColorInput.Event, Colors](initial, _.requiredColor, identity, isDisabled = true)
    val readonly =
      FormUi.color[ColorInput.Event, Colors](initial, _.requiredColor, identity, isReadOnly = true)
    for html <- List(disabled, readonly) do
      val trigger = find(html, "id", "requiredColor").getOrElse(fail("Missing trigger"))
      assert(trigger.attributes.exists {
        case NamedAttribute("disabled") => true; case Attribute("disabled", _) => true;
        case _ => false
      })
      assert(!trigger.attributes.exists { case _: HtmlEvent[?, ?] => true; case _ => false })
      assert(html.render.contains("#000000"))
    val submitted = initial.submit._1
    val (retained, effect) = submitted.updateColorInput(required, openEvent)
    assertEquals(retained, submitted)
    assertEquals(effect, PageEffect.None)

  test(
    "the public compiler interface requires typed values and separates initialization replacement"
  ):
    assert(!typeChecks("marcel.ui.InputType.Color"))
    assert(!typeChecks("marcel.ui.ColorInput.State.initial(\"#000000\")"))
    assert(!typeChecks("marcel.ui.ColorInput.State.initial().copy()"))
    assert(typeChecks("marcel.ui.ColorInput.State.fromDraft(\"#12\").reset().validate.result"))
