package marcel.test

import marcel.codec.*
import marcel.core.*
import marcel.forms.*
import marcel.policy.*
import marcel.read.*
import marcel.schema.*
import marcel.values.*
import marcel.page.*
import marcel.effects.Clock
import marcel.i18n.{I18n, Locale, Messages}
import marcel.ui.{FormUi, Input}
import munit.FunSuite
import scala.scalajs.js
import snabbdom.VNode
import tyrian.runtime.Rendering
import tyrian.{Event as HtmlEvent, *}

class TextDefaultsFormSpec extends FunSuite:
  final case class Texts(
      requiredText: String,
      optionalText: Option[String],
      sibling: MinLengthString[3]
  ) derives MarcelCodec

  given FormField[String] with
    def fieldDef(isRequired: Boolean): FieldDef = FieldDef.Str(isRequired, Some("Seed"))
    def constraints: List[FieldConstraint] = List(FieldConstraint.MinLength(3))
    def draft(value: String, locale: Locale): FieldDraft = FieldDraft.Text(value)
  given FormSchema[Texts] = FormSchema.product[Texts]

  object Save extends CommandSpec[Any, Unit, Texts, Unit]:
    def access: AccessRule[Any, Unit, Texts, Unit] = AccessRule.public[Any, Texts]
    def validate(args: Texts, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: Texts, db: TypedDb[Any]): List[EventDraft] = Nil

  override def beforeEach(context: BeforeEach): Unit = I18n.install(Messages.source)
  override def afterEach(context: AfterEach): Unit = I18n.install(Messages.source)

  private def initial: CommandFormHandle[Any, Unit, Texts] =
    Save.form.setValue(_.sibling, MinLengthString.unsafe[3]("Sibling"))

  private val requiredText = FormPath.select[Texts, String](_.requiredText)
  private val optionalText = FormPath.select[Texts, Option[String]](_.optionalText)

  private def control[B](
      form: CommandFormHandle[Any, Unit, Texts],
      field: FormPath[Texts, B],
      isTextarea: Boolean
  ): Html[Input.Observation] =
    if isTextarea then
      FormUi.textareaPath(form, field, elemId = field.name, onInput = identity[Input.Observation])
    else FormUi.inputPath(form, field, elemId = field.name, onInput = identity[Input.Observation])

  private def native(html: Html[Input.Observation]): VNode.Element =
    def find(node: VNode): Option[VNode.Element] = node match
      case element: VNode.Element if element.sel == "input" || element.sel == "textarea" =>
        Some(element)
      case element: VNode.Element => element.children.iterator.flatMap(find).nextOption()
      case _ => None
    find(Rendering.toVNode(html.map(_ => ()), (_: Unit) => (), _ => ()))
      .getOrElse(fail("Expected a native text control"))

  private def observe(html: Html[Input.Observation], raw: String): Input.Observation =
    def find(element: Elem[Input.Observation]): Option[HtmlEvent[Tyrian.Event, Input.Observation]] =
      element match
        case tag: Tag[Input.Observation] =>
          tag.attributes
            .collectFirst {
              case event: HtmlEvent[Tyrian.Event, Input.Observation] @unchecked
                  if event.name == "input" =>
                event
            }
            .orElse(tag.children.iterator.flatMap(find).nextOption())
        case _ => None
    val event =
      js.Dynamic.literal(target = js.Dynamic.literal(value = raw)).asInstanceOf[Tyrian.Event]
    find(html).getOrElse(fail("Expected the public input handler")).msg(event)

  private def submit(form: CommandFormHandle[Any, Unit, Texts], isAuthorized: Boolean) =
    if isAuthorized then form.submit(None, TypedDb.detached[Any](Map.empty), ()) else form.submit

  private def args(effect: PageEffect[?, Any, Unit]): Texts = effect match
    case PageEffect.Command(_, result: Texts, _) => result
    case other => fail(s"Expected typed text arguments, got $other")

  test("public selector and path controls show required and optional defaults without input"):
    val form = initial
    val controls = List(
      FormUi.input(form, _.requiredText, onInput = identity[Input.Observation]),
      FormUi.input(form, _.optionalText, onInput = identity[Input.Observation]),
      FormUi.textarea(form, _.requiredText, onInput = identity[Input.Observation]),
      FormUi.textarea(form, _.optionalText, onInput = identity[Input.Observation]),
      control(form, requiredText, false),
      control(form, optionalText, false),
      control(form, requiredText, true),
      control(form, optionalText, true)
    )
    controls.foreach(html => assertEquals(native(html).data.props.get("value"), Some[Any]("Seed")))
    assertEquals(form.edits, Map("sibling" -> "Sibling"))
    assertEquals(form.handle.defaultDrafts, Map.empty[String, String])
    for isAuthorized <- List(false, true) do
      assertEquals(
        args(submit(form, isAuthorized)._2),
        Texts("Seed", Some("Seed"), MinLengthString.unsafe[3]("Sibling"))
      )

  test("a default is rendered locally even when a sibling prevents record parsing"):
    val form = initial.setDraft(_.sibling, "x")
    assert(form.parse.isLeft)
    for isTextarea <- List(false, true); field <- List(requiredText, optionalText) do
      assertEquals(
        native(control(form, field, isTextarea)).data.props.get("value"),
        Some[Any]("Seed")
      )

  test("the first same-as-default observation records a raw draft without replacing the editor"):
    for isTextarea <- List(false, true); field <- List(requiredText, optionalText) do
      val form = initial
      val html = control(form, field, isTextarea)
      val observed = form.setInput(field, observe(html, "Seed"))
      assertEquals(observed.edits.get(field.name), Some("Seed"))
      assertEquals(observed.handle.defaultDrafts, Map.empty[String, String])
      assertEquals(native(control(observed, field, isTextarea)).data.key, native(html).data.key)

  test("explicit empty and invalid drafts stay visible and govern both submission routes"):
    for
      isTextarea <- List(false, true); field <- List(requiredText, optionalText);
      isAuthorized <- List(false, true)
    do
      val empty = initial.setInput(field, observe(control(initial, field, isTextarea), ""))
      assertEquals(native(control(empty, field, isTextarea)).data.props.get("value"), Some[Any](""))
      val (validated, effect) = submit(empty, isAuthorized)
      if field.name == "requiredText" then
        assertEquals(effect, PageEffect.None)
        assertEquals(validated.errorsOf(field).map(_.code.value), List("REQUIRED_FIELD_MISSING"))
      else assertEquals(args(effect), Texts("Seed", None, MinLengthString.unsafe[3]("Sibling")))
      val invalid = initial.setInput(field, observe(control(initial, field, isTextarea), "x"))
      val (rejected, rejectedEffect) = submit(invalid, isAuthorized)
      assertEquals(rejectedEffect, PageEffect.None)
      assertEquals(
        native(control(rejected, field, isTextarea)).data.props.get("value"),
        Some[Any]("x")
      )
      assertEquals(rejected.errorsOf(field).map(_.code.value), List("MIN_LENGTH"))
      val corrected =
        rejected.setInput(field, observe(control(rejected, field, isTextarea), "Corrected"))
      val expected =
        if field.name == "requiredText" then
          Texts("Corrected", Some("Seed"), MinLengthString.unsafe[3]("Sibling"))
        else Texts("Seed", Some("Corrected"), MinLengthString.unsafe[3]("Sibling"))
      assertEquals(args(submit(corrected, isAuthorized)._2), expected)

  test("typed None and overrides win while reset restores initial values and missing defaults"):
    val form = initial.setValue(_.optionalText, Option.empty[String])
    for isTextarea <- List(false, true) do
      assertEquals(
        native(control(form, optionalText, isTextarea)).data.props.get("value"),
        Some[Any]("")
      )
    val seeded: FormHandle[Texts] =
      initial.handle.copy(defaultDrafts = Map("requiredText" -> "Initial"))
    val seededForm: CommandFormHandle[Any, Unit, Texts] = initial.copy(handle = seeded)
    val edited = seededForm
      .setValue(_.requiredText, "Override")
      .setValue(_.optionalText, Some("Override"))
    val reset = edited.reset.reset.setValue(_.sibling, MinLengthString.unsafe[3]("Sibling"))
    for isTextarea <- List(false, true) do
      assertEquals(
        native(control(edited, requiredText, isTextarea)).data.props.get("value"),
        Some[Any]("Override")
      )
      assertEquals(
        native(control(reset, requiredText, isTextarea)).data.props.get("value"),
        Some[Any]("Initial")
      )
      assertEquals(
        native(control(reset, optionalText, isTextarea)).data.props.get("value"),
        Some[Any]("Seed")
      )
    for isAuthorized <- List(false, true) do
      assertEquals(
        args(submit(form, isAuthorized)._2),
        Texts("Seed", None, MinLengthString.unsafe[3]("Sibling"))
      )
      assertEquals(
        args(submit(reset, isAuthorized)._2),
        Texts("Initial", Some("Seed"), MinLengthString.unsafe[3]("Sibling"))
      )
