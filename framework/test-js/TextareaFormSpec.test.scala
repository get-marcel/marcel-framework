package marcel.test

import io.circe.{Encoder, Json}
import java.util.concurrent.atomic.AtomicReference
import marcel.codec.*
import marcel.core.*
import marcel.forms.*
import marcel.policy.*
import marcel.read.*
import marcel.schema.*
import marcel.values.*
import marcel.page.*
import marcel.effects.Clock
import marcel.i18n.{Catalog, CatalogEntry, I18n, Locale, Messages}
import marcel.ui.{FormUi, Input, Textarea}
import munit.FunSuite
import org.scalajs.dom
import scala.scalajs.js
import snabbdom.VNode
import tyrian.runtime.Rendering
import tyrian.{Event as HtmlEvent, *}

class TextareaFormSpec extends FunSuite:
  final case class Notes(
      text: MinLengthString[3],
      note: Option[String],
      data: Json,
      extra: Option[Json],
      sibling: String
  ) derives MarcelCodec
  object Notes:
    given MarcelValidator[Notes] = MarcelValidator(value =>
      if value.sibling == "Restricted" then
        List(ValidationError.Field("note", ValidationCode.InvalidForm))
      else Nil
    )

  object Save extends CommandSpec[Any, Unit, Notes, Unit]:
    def access: AccessRule[Any, Unit, Notes, Unit] = AccessRule.public[Any, Notes]
    def validate(args: Notes, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: Notes, db: TypedDb[Any]): List[EventDraft] = Nil

  override def beforeEach(context: BeforeEach): Unit = I18n.install(Messages.source)
  override def afterEach(context: AfterEach): Unit = I18n.install(Messages.source)

  private def initial: CommandFormHandle[Any, Unit, Notes] =
    val seeds = Map("text" -> "Initial", "data" -> "{}", "sibling" -> "Valid")
    CommandFormHandle(
      Save,
      FormHandle[Notes](defaultDrafts = seeds, locale = I18n.inputLocale)
    )

  private def control[B](
      form: CommandFormHandle[Any, Unit, Notes],
      field: FormPath[Notes, B]
  ): Html[Input.Observation] =
    FormUi
      .textareaPath(form, field, elemId = field.name, onInput = identity[Input.Observation])
      .setKey("caller")

  private def observe[M](html: Html[M], raw: String): M =
    def find(element: Elem[M]): Option[HtmlEvent[Tyrian.Event, M]] = element match
      case tag: Tag[M] =>
        tag.attributes
          .collectFirst {
            case event: HtmlEvent[Tyrian.Event, M] @unchecked if event.name == "input" => event
          }
          .orElse(tag.children.iterator.flatMap(find).nextOption())
      case _ => None
    val event =
      js.Dynamic.literal(target = js.Dynamic.literal(value = raw)).asInstanceOf[Tyrian.Event]
    find(html).getOrElse(fail("Expected public textarea input handler")).msg(event)

  private def vnode[M](html: Html[M]): VNode.Element =
    Rendering.toVNode(html.map(_ => ()), (_: Unit) => (), _ => ()) match
      case element: VNode.Element => element
      case other => fail(s"Expected textarea wrapper, got $other")

  private def nativeIn(node: VNode): Option[VNode.Element] = node match
    case element: VNode.Element if element.sel == "textarea" => Some(element)
    case element: VNode.Element => element.children.iterator.flatMap(nativeIn).nextOption()
    case _ => None

  private def native[M](html: Html[M]): VNode.Element =
    nativeIn(vnode(html)).getOrElse(fail("Expected native textarea"))

  private def editor[M](html: Html[M]): VNode.Element = vnode(html).children.toList match
    case List(keyed: VNode.Element) => keyed
    case other => fail(s"Expected one keyed editor, got $other")

  private val eventEffects = Set("preventDefault", "stopPropagation", "stopImmediatePropagation")

  private final case class Dispatched[M](message: M, calledEventEffects: Set[String])

  private def dispatchInvalid[M](html: Html[M], raw: String): Dispatched[M] =
    val emitted = new AtomicReference(List.empty[M])
    val calledEffects = new AtomicReference(Set.empty[String])
    def record(effect: String): js.Function0[Unit] = () =>
      val _ = calledEffects.updateAndGet(_ + effect)
    val event = js.Dynamic.literal(
      target = js.Dynamic.literal(
        value = raw,
        minLength = 3,
        cloneNode = (() => js.Dynamic.literal(value = "")): js.Function0[js.Dynamic],
        validity = js.Dynamic.literal(
          valueMissing = raw.isEmpty,
          tooShort = raw.nonEmpty,
          tooLong = false,
          patternMismatch = false,
          typeMismatch = false
        )
      ),
      preventDefault = record("preventDefault"),
      stopPropagation = record("stopPropagation"),
      stopImmediatePropagation = record("stopImmediatePropagation")
    )
    val rendered = Rendering.toVNode(
      html,
      message =>
        val _ = emitted.updateAndGet(message :: _)
      ,
      _ => fail("Unexpected navigation")
    )
    val textarea = nativeIn(rendered).getOrElse(fail("Expected native textarea"))
    val handler =
      textarea.data.on.getOrElse("invalid", fail("Expected a rendered invalid listener"))
    handler.cbs.foreach(_(event.asInstanceOf[dom.Event], textarea))
    emitted.get match
      case List(message) => Dispatched(message, calledEffects.get)
      case other => fail(s"Expected one message from the invalid listener, got $other")

  private val note = FormPath[Notes, Option[String]]("note")
  private val data = FormPath[Notes, Json]("data")
  private val extra = FormPath[Notes, Option[Json]]("extra")
  private val text = FormPath[Notes, MinLengthString[3]]("text")

  private def entered[B](
      form: CommandFormHandle[Any, Unit, Notes],
      field: FormPath[Notes, B],
      raw: String
  ): CommandFormHandle[Any, Unit, Notes] =
    form.setInput(field, observe(control(form, field), raw))

  private def submit(form: CommandFormHandle[Any, Unit, Notes], authorized: Boolean) =
    if authorized then form.submit(None, TypedDb.detached[Any](Map.empty), ()) else form.submit

  private def command(effect: PageEffect[?, Any, Unit]): (Notes, ClientReqId) = effect match
    case PageEffect.Command(_, args: Notes, Some(request)) => (args, request)
    case other => fail(s"Expected typed textarea command, got $other")

  test(
    "standalone observations retain identity; explicit repeated reset replaces the native editor"
  ):
    def render(value: Input.Value): Html[Input.Observation] =
      Textarea(value, "standalone", onInput = Some(identity[Input.Observation])).setKey("caller")
    val seed = Input.Value.initial("Seed")
    val edited = seed.updated(observe(render(seed), "Draft"))
    assertEquals(edited.value, "Draft")
    assertEquals(editor(render(edited)).data.key, editor(render(seed)).data.key)
    val reset = edited.reset("Seed").reset("Seed")
    assertEquals(reset.value, "Seed")
    assert(editor(render(reset)).data.key != editor(render(seed)).data.key)
    assertEquals(vnode(render(reset)).data.key, vnode(render(seed)).data.key)
    assertEquals(reset.reset().value, "")

  test(
    "coalesced reset and both replacement setters change native identity and submit the current owner"
  ):
    val before = control(initial, note)
    val edited = entered(initial, note, "Draft")
    assertEquals(native(control(edited, note)).data.key, native(before).data.key)
    val replacements = List(
      edited.reset.reset,
      edited.setValue(_.note, Option.empty[String]),
      edited.setDraft(note, "")
    )
    for replacement <- replacements do
      val after = control(replacement, note)
      assertEquals(native(after).data.props.get("value"), Some[Any](""))
      assert(native(after).data.key != native(before).data.key)
      assertEquals(vnode(after).data.key, vnode(before).data.key)
      for authorized <- List(false, true) do
        assertEquals(
          command(submit(replacement, authorized)._2)._1,
          Notes(MinLengthString.unsafe[3]("Initial"), None, Json.obj(), None, "Valid")
        )
    assertEquals(
      native(control(initial.setDraft(_.sibling, "Changed"), note)).data.key,
      native(before).data.key
    )

  test(
    "String and Json fields distinguish missing, optional absence, malformed content and correction on both submits"
  ):
    for authorized <- List(false, true) do
      for (field, raw, expected) <- List(
          (text, "  ", "REQUIRED_FIELD_MISSING"),
          (data, "", "REQUIRED_FIELD_MISSING"),
          (data, "{", "TYPE_MISMATCH"),
          (extra, "{", "TYPE_MISMATCH")
        )
      do
        val draft = entered(initial, field, raw)
        assertEquals(draft.valueOf(field), raw)
        assertEquals(draft.errorsOf(field), Nil)
        val (rejected, effect) = submit(draft, authorized)
        assertEquals(effect, PageEffect.None)
        assertEquals(rejected.errorsOf(field).map(_.code.value), List(expected))
      assertEquals(command(submit(entered(initial, extra, ""), authorized)._2)._1.extra, None)
      val invalid = submit(entered(initial, extra, "{"), authorized)._1
      val corrected =
        entered(entered(invalid, note, "  Multiline\ntext  "), extra, "{\"fixed\":true}")
      assertEquals(corrected.errorsOf(extra), Nil)
      assertEquals(
        summon[Encoder[Notes]].apply(command(submit(corrected, authorized)._2)._1).noSpaces,
        "{\"text\":\"Initial\",\"note\":\"Multiline\\ntext\",\"data\":{},\"extra\":{\"fixed\":true},\"sibling\":\"Valid\"}"
      )

  test("schema errors remain translated and linked to their native textarea"):
    I18n.install(
      Messages.of(
        Locale.PtBr,
        Catalog(Locale.PtBr, Map("Invalid value" -> CatalogEntry.Text("Valor inválido")), Map.empty)
      )
    )
    val rejected = entered(initial, extra, "{").submit._1
    val html = control(rejected, extra).render
    assert(html.contains("aria-invalid=\"true\""), html)
    assert(html.contains("aria-describedby=\"extra-error\""), html)
    val errors = FormUi.fieldErrorsPath(rejected, extra, elemId = "extra").render
    assert(errors.contains("Valor inválido"), errors)
    assert(
      errors.contains("id=\"extra-error\"") && errors.contains("role=\"alert\"") && errors.contains(
        "aria-live=\"assertive\""
      ),
      errors
    )

  test("native invalid shows required and MIN_LENGTH failures as a linked alert until corrected"):
    for (raw, code, message) <- List(
        ("", "REQUIRED_FIELD_MISSING", "This field is required"),
        ("a", "MIN_LENGTH", "Must have at least 3 characters")
      )
    do
      val editing = entered(initial, text, raw)
      assertEquals(editing.errorsOf(text), Nil)
      assert(!native(control(editing, text)).data.attrs.contains("aria-invalid"))
      val dispatched = dispatchInvalid(control(editing, text), raw)
      assertEquals(dispatched.calledEventEffects, Set.empty[String])
      val validated = editing.setInput(text, dispatched.message)
      assertEquals(validated.valueOf(text), raw)
      assertEquals(validated.errorsOf(text).map(_.code.value), List(code))
      val html = control(validated, text).render
      assert(html.contains("aria-invalid=\"true\""), html)
      assert(html.contains("aria-describedby=\"text-error\""), html)
      val alert = FormUi.fieldErrorsPath(validated, text, elemId = "text").render
      assert(alert.contains(message), alert)
      assert(alert.contains("id=\"text-error\"") && alert.contains("role=\"alert\""), alert)
      val corrected = entered(validated, text, "Fixed")
      assertEquals(
        native(control(corrected, text)).data.key,
        native(control(editing, text)).data.key
      )
      assertEquals(corrected.errorsOf(text), Nil)
      assertEquals(command(corrected.submit._2)._1.text, MinLengthString.unsafe[3]("Fixed"))

  test("a caller invalid listener replaces the form's forwarding and keeps its own event handling"):
    type Owned = Either[String, Input.Observation]
    val forward: Input.Observation => Owned = Right(_)
    val callerListener = HtmlEvent[Tyrian.Event, Owned]("invalid", _ => Left("caller check"))
    val html = FormUi.textareaPath(
      entered(initial, text, "a"),
      text,
      elemId = "text",
      onInput = forward,
      attrs = List(callerListener)
    )
    assertEquals(dispatchInvalid(html, "a"), Dispatched[Owned](Left("caller check"), eventEffects))

  test(
    "unchanged observations preserve record and external feedback while changed fields retain siblings"
  ):
    val editing = entered(initial, note, "Alpha")
    val record = editing.setValue(_.sibling, "Restricted").submit._1
    val invalidSibling = record.setDraft(text, "")
    assertEquals(
      entered(invalidSibling, note, "Alpha").errorsOf(note).map(_.code.value),
      List("INVALID_FORM")
    )
    val external = editing.withErrors(
      List(
        ValidationError.Field("note", ValidationCode.InvalidForm),
        ValidationError.Field("sibling", ValidationCode.InvalidForm)
      )
    )
    assertEquals(entered(external, note, "Alpha").errorsOf(note), external.errorsOf(note))
    val corrected = entered(external, note, "Beta")
    assertEquals(corrected.errorsOf(note), Nil)
    assertEquals(corrected.errorsOf("sibling"), external.errorsOf("sibling"))
    val rendered = control(editing, note)
    val (submitted, effect) = editing.submit
    val confirmed = submitted.confirm(command(effect)._2)
    assert(confirmed.setInput(note, observe(rendered, "Alpha")).confirmed)
    val current = confirmed.setInput(note, observe(rendered, "Beta"))
    assert(!current.confirmed)
    assertEquals(command(current.submit._2)._1.note, Some("Beta"))

  test(
    "eager clear resets identity, rejection restores drafts and confirmation retains initial values"
  ):
    val editing = entered(initial, note, "Pending").clearOnConfirm
    val (pending, effect) = editing.submit
    assertEquals(pending.valueOf(note), "")
    assert(native(control(editing, note)).data.key != native(control(pending, note)).data.key)
    assert(control(pending, note).render.contains("readonly=\"\""))
    val request = command(effect)._2
    val rejected = pending.reject(request, Nil)
    assertEquals(rejected.valueOf(note), "Pending")
    assertEquals(command(rejected.submit._2)._1.note, Some("Pending"))
    val confirmed = pending.confirm(request)
    assertEquals(confirmed.valueOf(note), "")
    assertEquals(confirmed.valueOf(text), "Initial")
