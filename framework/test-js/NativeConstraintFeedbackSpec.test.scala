package marcel.ui

import cats.data.NonEmptyList
import io.circe.Encoder
import java.time.{LocalDate, YearMonth}
import marcel.codec.*
import marcel.core.*
import marcel.forms.*
import marcel.native.*
import marcel.policy.*
import marcel.read.*
import marcel.schema.*
import marcel.values.*
import marcel.interop.*
import marcel.page.*
import marcel.effects.Clock
import marcel.i18n.{Catalog, CatalogEntry, EnumCopy, I18n, Locale, Messages, enumCopy}
import marcel.test.FakeCustomElements
import munit.FunSuite
import org.scalajs.dom
import scala.reflect.ClassTag
import scala.scalajs.js
import snabbdom.{AttrValue, PatchedVNode, VNode}
import snabbdom.modules.Props
import tyrian.Html.attribute
import tyrian.runtime.Rendering
import tyrian.{Event as HtmlEvent, *}

class NativeConstraintFeedbackSpec extends FunSuite:
  enum Choice derives EnumCodec:
    case BRL, USD

  given EnumCopy[Choice] = enumCopy[Choice]

  final case class Price(price: MoneyCents["BRL"], discount: Option[MoneyCents["BRL"]])
      derives MarcelCodec
  final case class Profile(code: String, note: Option[String], phone: Option[PhoneNumber])
      derives MarcelCodec
  final case class Pick(requiredChoice: Choice, optionalChoice: Option[Choice], sibling: String)
      derives MarcelCodec
  final case class Calendar(
      date: LocalDate,
      month: YearMonth,
      days: DateInterval.Inclusive,
      months: MonthInterval.Inclusive
  ) derives MarcelCodec

  object SavePrice extends CommandSpec[Any, Unit, Price, Unit]:
    def access: AccessRule[Any, Unit, Price, Unit] = AccessRule.public[Any, Price]
    def validate(args: Price, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: Price, db: TypedDb[Any]): List[EventDraft] = Nil

  object SaveProfile extends CommandSpec[Any, Unit, Profile, Unit]:
    def access: AccessRule[Any, Unit, Profile, Unit] = AccessRule.public[Any, Profile]
    def validate(args: Profile, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: Profile, db: TypedDb[Any]): List[EventDraft] = Nil

  object SavePick extends CommandSpec[Any, Unit, Pick, Unit]:
    def access: AccessRule[Any, Unit, Pick, Unit] = AccessRule.public[Any, Pick]
    def validate(args: Pick, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: Pick, db: TypedDb[Any]): List[EventDraft] = Nil

  object SaveCalendar extends CommandSpec[Any, Unit, Calendar, Unit]:
    def access: AccessRule[Any, Unit, Calendar, Unit] = AccessRule.public[Any, Calendar]
    def validate(args: Calendar, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: Calendar, db: TypedDb[Any]): List[EventDraft] = Nil

  private type Form[A] = CommandFormHandle[Any, Unit, A]

  private def blank[A](spec: CommandSpec[Any, Unit, A, Unit])(using FormSchema[A]): Form[A] =
    spec.form

  private def built[A](result: Either[IntervalError, A]): A =
    result.fold(error => fail(s"Expected a valid interval, got $error"), identity)

  private val required = "Este campo é obrigatório"
  private val format = "Informe um valor no formato solicitado"

  override def beforeEach(context: BeforeEach): Unit =
    I18n.install(
      Messages.of(
        Locale.PtBr,
        Catalog(
          Locale.PtBr,
          Map(
            "This field is required" -> CatalogEntry.Text(required),
            "Enter a value in the requested format" -> CatalogEntry.Text(format),
            "Enter an amount in the format {example}" ->
              CatalogEntry.Text("Digite um valor no formato {example}"),
            "Choose one of the available options" ->
              CatalogEntry.Text("Escolha uma das opções disponíveis")
          ),
          Map.empty
        )
      )
    )
  override def afterEach(context: AfterEach): Unit = I18n.install(Messages.source)

  private def browserEvent(raw: String, failed: String, inputType: String): js.Dynamic =
    js.Dynamic.literal(
      target = js.Dynamic.literal(
        value = raw,
        `type` = inputType,
        minLength = 4,
        maxLength = 6,
        cloneNode = (() => js.Dynamic.literal(value = "")): js.Function0[js.Dynamic],
        validity = js.Dynamic.literal(
          valueMissing = failed == "valueMissing",
          tooShort = failed == "tooShort",
          tooLong = failed == "tooLong",
          patternMismatch = failed == "patternMismatch",
          typeMismatch = failed == "typeMismatch",
          badInput = false
        )
      ),
      key = "",
      defaultPrevented = false,
      preventDefault =
        ((self: js.Dynamic) => self.defaultPrevented = true): js.ThisFunction0[js.Dynamic, Unit],
      stopPropagation = (() => ()): js.Function0[Unit],
      stopImmediatePropagation = (() => ()): js.Function0[Unit]
    )

  private def fire[M](
      html: Html[M],
      eventName: String,
      raw: String,
      isMissing: Boolean = false,
      inputType: String = "text",
      failed: String = "patternMismatch"
  ): M =
    def find(element: Elem[M]): Option[HtmlEvent[Tyrian.Event, M]] = element match
      case tag: Tag[M] =>
        tag.attributes
          .collect {
            case event: HtmlEvent[Tyrian.Event, M] @unchecked if event.name == eventName => event
          }
          .lastOption
          .orElse(tag.children.iterator.flatMap(find).nextOption())
      case _ => None
    find(html)
      .getOrElse(fail(s"Expected a rendered $eventName listener"))
      .msg(
        browserEvent(raw, if isMissing then "valueMissing" else failed, inputType)
          .asInstanceOf[Tyrian.Event]
      )

  private def vnode[M](html: Html[M]): VNode =
    Rendering.toVNode(html.map(_ => ()), (_: Unit) => (), _ => ())

  private def controls(node: VNode): List[VNode.Element] = node match
    case element: VNode.Element if Set("input", "textarea", "select").contains(element.sel) =>
      List(element)
    case element: VNode.Element => element.children.toList.flatMap(controls)
    case _ => Nil

  private def native[M](html: Html[M]): VNode.Element =
    controls(vnode(html)).headOption.getOrElse(fail("Expected a native control"))

  private def typeOf(control: VNode.Element): Option[AttrValue] = control.data.attrs.get("type")

  private val text = Some(AttrValue.StringAttrValue("text"))

  private def argsOf[A: ClassTag](effect: PageEffect[?, Any, Unit]): A = effect match
    case PageEffect.Command(_, args: A, _) => args
    case other => fail(s"Expected a typed command, got $other")

  private def assertLinkedAlert[M](control: Html[M], alert: Html[M], id: String, text: String) =
    val rendered = control.render
    assert(rendered.contains("aria-invalid=\"true\""), rendered)
    assert(rendered.contains(s"aria-describedby=\"$id-error\""), rendered)
    val shown = alert.render
    assert(shown.contains(s"id=\"$id-error\"") && shown.contains("role=\"alert\""), shown)
    assert(shown.contains(text), shown)

  private def tagOf[M](html: Html[M]): Tag[M] = html match
    case tag: Tag[M] => tag
    case other => fail(s"Expected a rendered element, got $other")

  test("bound money forwards native required rejection and submits the corrected typed cents"):
    val form = blank(SavePrice)
    def html(current: Form[Price]) =
      FormUi.money(
        current,
        _.price,
        elemId = "price",
        isRequired = true,
        onInput = identity[Input.Observation]
      )
    def typed(current: Form[Price], raw: String) =
      current.setInput(_.price, fire(html(current), "input", raw))
    val rejected = form.setInput(_.price, fire(html(form), "invalid", "", isMissing = true))
    assertEquals(
      rejected.errorsOf(_.price),
      List(ValidationError.Field("price", ValidationCode.RequiredFieldMissing))
    )
    assertLinkedAlert(html(rejected), FormUi.fieldErrors(rejected, _.price), "price", required)
    val (wrongLocale, wrongEffect) = typed(rejected, "19.90").submit
    assertEquals(wrongEffect, PageEffect.None)
    assertEquals(wrongLocale.errorsOf(_.price).map(_.code.value), List("INVALID_MONEY"))
    assert(FormUi.fieldErrors(wrongLocale, _.price).render.contains("Digite um valor no formato"))
    assertEquals(
      argsOf[Price](typed(rejected, "19,90").submit._2),
      Price(MoneyCents.unsafe["BRL"](1990L), None)
    )
    assertEquals(argsOf[Price](typed(form, "1990").submit._2).price.value, 199000L)

  private def keyedChild[M](html: Html[M]): Tag[M] = tagOf(html).children match
    case List(child: Tag[M] @unchecked) => child
    case other => fail(s"Expected one keyed child, got $other")

  private def firstChild[M](html: Html[M]): Tag[M] = tagOf(html).children match
    case (child: Tag[M] @unchecked) :: _ => child
    case other => fail(s"Expected a rendered first child, got $other")

  test("standalone money emits edits and preserves locale parse errors"):
    def html(value: Input.Value, attrs: List[Attr[Input.Observation]] = Nil) =
      MoneyInput(
        value,
        identity[Input.Observation],
        elemId = "standalone",
        isRequired = true,
        attrs = attrs
      )
    val empty = html(Input.Value.empty)
    assertEquals(native(empty).data.on.get("invalid"), None)
    val corrected = Input.Value.empty.updated(fire(empty, "input", "19,90"))
    assertEquals(
      MoneyText.parse["BRL"](corrected.value, I18n.inputLocale),
      Right(Some(MoneyCents.unsafe["BRL"](1990L)))
    )
    val wrongLocale = Input.Value.empty.updated(fire(empty, "input", "19.90"))
    val help = List[Attr[Input.Observation]](attribute("aria-describedby", "standalone-help"))
    val shown = html(wrongLocale, help).render
    assert(shown.contains("Digite um valor no formato 19,90"), shown)
    assert(shown.contains("aria-describedby=\"standalone-help standalone-error\""), shown)
    assert(html(corrected, help).render.contains("aria-describedby=\"standalone-help\""))

  test("standalone Input and Textarea report edits only and ignore validation observations"):
    val renderers: List[Input.Value => Html[Input.Observation]] = List(
      value => Input(value, "loose", required = true, onInput = Some(identity)),
      value => Textarea(value, "loose", isRequired = true, onInput = Some(identity))
    )
    for html <- renderers do
      val empty = html(Input.Value.empty)
      val edited = Input.Value.empty.updated(fire(empty, "input", "Ana"))
      assertEquals(edited.value, "Ana")
      val validation =
        Input.Observation.rejected(
          NativeRejection.Missing,
          edited.revision,
          edited.value,
          edited.value,
          isRenderedDraftDisplayed = true
        )
      assertEquals(html(edited.updated(validation)).render, html(edited).render)

  test("text, choice and radio editors keep one wrapper with or without a browser registry"):
    val owned = List[Attr[String]](HtmlEvent[Tyrian.Event, String]("invalid", _ => "mine"))
    def editors(isRequired: Boolean, attrs: List[Attr[String]]): List[Html[String]] =
      val requiredAttr = if isRequired then List(attribute("required", "")) else Nil
      List(
        keyedChild(Input(Input.Value.empty, "plain", required = isRequired, attrs = attrs)),
        keyedChild(Textarea(Input.Value.empty, "note", isRequired = isRequired, attrs = attrs)),
        firstChild(
          firstChild(
            MoneyInput(
              Input.Value.empty,
              _ => "edit",
              "price",
              isRequired = isRequired,
              attrs = attrs
            )
          )
        ),
        Checkbox(elemId = "consent", required = isRequired, attrs = attrs),
        RadioGroupItem("plan", "pro", attrs = requiredAttr ++ attrs)
      )
    for
      isRequired <- List(true, false)
      attrs <- List(Nil, owned)
    do
      val browserless = editors(isRequired, attrs)
      assertEquals(browserless.map(tagOf(_).name).distinct, List("marcel-native-feedback"))
      val registered = FakeCustomElements.installedDuring {
        val rendered = editors(isRequired, attrs).map(_.render)
        val registry = js.Dynamic.global.window.customElements.defined
        assert(registry.has("marcel-native-feedback").asInstanceOf[Boolean])
        rendered
      }
      assertEquals(registered, browserless.map(_.render))
    for editor <- editors(isRequired = true, owned) do
      assertEquals(fire(editor, "invalid", "", isMissing = true), "mine")

  test("bound browser-only rules show translated feedback without gating a later native submit"):
    val form = blank(SaveProfile).setValue(_.code, "abc")
    def code(current: Form[Profile], rule: List[Attr[Input.Observation]]) =
      FormUi.input(
        current,
        _.code,
        elemId = "code",
        attrs = rule,
        onInput = identity[Input.Observation]
      )
    val digitsOnly = List[Attr[Input.Observation]](attribute("pattern", "[0-9]+"))
    val rejected = form.setInput(_.code, fire(code(form, digitsOnly), "invalid", "abc"))
    assertEquals(
      rejected.errorsOf(_.code),
      List(ValidationError.Field("code", ValidationCode.InvalidFormat))
    )
    assertLinkedAlert(
      code(rejected, digitsOnly),
      FormUi.fieldErrors(rejected, _.code),
      "code",
      format
    )
    for (submitted, effect) <- List(
        rejected.submit,
        rejected.submit(None, TypedDb.detached[Any](Map.empty), ())
      )
    do
      assertEquals(argsOf[Profile](effect).code, "abc")
      assertEquals(submitted.errorsOf(_.code), Nil)
    val missing = rejected.setInput(_.code, fire(code(rejected, digitsOnly), "input", ""))
    for (submitted, effect) <- List(
        missing.submit,
        missing.submit(None, TypedDb.detached[Any](Map.empty), ())
      )
    do
      assertEquals(effect, PageEffect.None)
      assertEquals(submitted.errorsOf(_.code).map(_.code.value), List("REQUIRED_FIELD_MISSING"))
    def note(current: Form[Profile]) =
      FormUi.textarea(
        current,
        _.note,
        attrs = List(attribute("required", "")),
        onInput = identity[Input.Observation]
      )
    val noteMissing = form.setInput(_.note, fire(note(form), "invalid", "", isMissing = true))
    assertEquals(noteMissing.errorsOf(_.note).map(_.code.value), List("REQUIRED_FIELD_MISSING"))
    def phone(current: Form[Profile]) =
      FormUi.phone(current, _.phone, onInput = identity[Input.Observation])
    val phoneMissing = form.setInput(_.phone, fire(phone(form), "invalid", "", true))
    assertEquals(phoneMissing.errorsOf(_.phone).map(_.code.value), List("REQUIRED_FIELD_MISSING"))

  test("a bound editor the browser accepts again retires only its browser-only reason"):
    val form = blank(SaveProfile).setValue(_.code, "abc")
    def code(current: Form[Profile]) =
      FormUi.input(
        current,
        _.code,
        elemId = "code",
        attrs = List(attribute("pattern", "[0-9]+")),
        onInput = identity[Input.Observation]
      )
    def note(current: Form[Profile]) =
      FormUi.textarea(
        current,
        _.note,
        attrs = List(attribute("required", "")),
        onInput = identity[Input.Observation]
      )
    def acceptedBy(html: Html[Input.Observation]) = fire(html, ImperativeWidget.EventName, "")
    val watch = "<marcel-native-acceptance"
    assert(!code(form).render.contains(watch))
    val rejected: Form[Profile] = form
      .setInput(_.code, fire(code(form), "invalid", "abc"))
      .setInput(_.note, fire(note(form), "invalid", "", isMissing = true))
      .copy(confirmed = true)
    assert(code(rejected).render.contains(watch))
    assert(note(rejected).render.contains(watch))
    val accepted = rejected.setInput(_.code, acceptedBy(code(rejected)))
    assertEquals(accepted.errorsOf(_.code), Nil)
    assertEquals(accepted.valueOf(_.code), "abc")
    assertEquals(accepted.confirmed, true)
    assert(!code(accepted).render.contains(watch))
    assertEquals(accepted.errorsOf(_.note).map(_.code.value), List("REQUIRED_FIELD_MISSING"))
    val server = ValidationError.Field("code", ValidationCode.TypeMismatch)
    val reviewed = rejected.withErrors(List(server)).setInput(_.code, acceptedBy(code(rejected)))
    assertEquals(reviewed.errorsOf(_.code), List(server))
    val cleared = form.setInput(_.code, Input.Observation(""))
    val schemaRejected =
      cleared.setInput(_.code, fire(code(cleared), "invalid", "", isMissing = true))
    assert(!code(schemaRejected).render.contains(watch))
    assertEquals(schemaRejected.setInput(_.code, acceptedBy(code(rejected))), schemaRejected)
    val edited = rejected.setInput(_.code, Input.Observation("def"))
    val editedRejection = edited.setInput(_.code, fire(code(edited), "invalid", "def"))
    assertEquals(editedRejection.setInput(_.code, acceptedBy(code(rejected))), editedRejection)
    val replaced = rejected.setValue(_.code, "abc")
    val rejectedAgain = replaced.setInput(_.code, fire(code(replaced), "invalid", "abc"))
    assertEquals(rejectedAgain.setInput(_.code, acceptedBy(code(rejected))), rejectedAgain)

  test("browser-only length, type and unmodeled rules each show a truthful translated reason"):
    val form = blank(SaveProfile).setValue(_.code, "abc")
    val html = FormUi.input(
      form,
      _.code,
      elemId = "code",
      attrs = List(attribute("minlength", "4"), attribute("maxlength", "6")),
      onInput = identity[Input.Observation]
    )
    def rejectedBy(failed: String) =
      form.setInput(_.code, fire(html, "invalid", "abc", failed = failed)).errorsOf(_.code)
    val minimum = ValidationCode.MinLength
    val maximum = ValidationCode.MaxLength
    assertEquals(
      rejectedBy("tooShort"),
      List(ValidationError.Field("code", minimum, minimum.args("min" -> 4)))
    )
    assertEquals(
      rejectedBy("tooLong"),
      List(ValidationError.Field("code", maximum, maximum.args("max" -> 6)))
    )
    assertEquals(
      rejectedBy("typeMismatch"),
      List(ValidationError.Field("code", ValidationCode.InvalidFormat))
    )
    assertEquals(
      rejectedBy("rangeOverflow"),
      List(ValidationError.Field("code", ValidationCode.TypeMismatch))
    )

  test("the controlled input patch preserves a live native edit and writes a different value"):
    def html(form: Form[Profile]) =
      FormUi.input(
        form,
        _.code,
        attrs = List(attribute("minlength", "8")),
        onInput = identity[Input.Observation]
      )
    val form = blank(SaveProfile).setValue(_.code, "")
    val browserEdit = form.setInput(_.code, fire(html(form), "input", "abc"))
    val initial = native(html(form))
    val edited = native(html(browserEdit))
    var liveValue = "abc"
    var valueAssignments = List.empty[String]
    val get: js.Function0[String] = () => liveValue
    val set: js.Function1[String, Unit] = value =>
      liveValue = value
      valueAssignments = value :: valueAssignments
    val input = js.Dynamic.literal(
      namespaceURI = "http://www.w3.org/1999/xhtml",
      localName = "input",
      `type` = "text"
    )
    val _ = js.Dynamic.global.Object
      .defineProperty(input, "value", js.Dynamic.literal(get = get, set = set))
    val node = input.asInstanceOf[dom.Element]
    val update = Props.module.update.getOrElse(fail("Expected the property update hook"))
    update(PatchedVNode.Element(initial.sel, initial.data, Nil, node), edited)
    assertEquals(valueAssignments, Nil)
    assertEquals(liveValue, "abc")
    val replacement = native(html(browserEdit.setInput(_.code, Input.Observation("12345678"))))
    update(PatchedVNode.Element(edited.sel, edited.data, Nil, node), replacement)
    assertEquals(valueAssignments, List("12345678"))
    assertEquals(liveValue, "12345678")

  test("a native reason from an earlier rendered revision never labels a replacement"):
    val form = blank(SaveProfile).setValue(_.code, "abc")
    val earlier =
      FormUi.input(form, _.code, elemId = "code", onInput = identity[Input.Observation])
    val stale = fire(earlier, "invalid", "abc")
    val replaced = form.setValue(_.code, "abc")
    assertEquals(replaced.setInput(_.code, stale), replaced)
    val cleared = form.reset
    assertEquals(cleared.setInput(_.code, stale), cleared)

  test("a bound rejection of the browser's normalized display labels the stored draft"):
    val form = blank(SaveProfile).setValue(_.code, "  abc  ")
    def code(current: Form[Profile]) =
      FormUi.input(
        current,
        _.code,
        inputType = InputType.Email,
        elemId = "code",
        onInput = identity[Input.Observation]
      )
    val formatError = List(ValidationError.Field("code", ValidationCode.InvalidFormat))
    val revision = form.handle.inputRevisions.current("code")
    val normalized = Input.Observation.rejected(
      NativeRejection.Format,
      revision,
      raw = "abc",
      renderedDraft = "  abc  ",
      isRenderedDraftDisplayed = true
    )
    val rejected = form.setInput(_.code, normalized)
    assertEquals(rejected.errorsOf(_.code), formatError)
    assertEquals(rejected.valueOf(_.code), "  abc  ")
    assertLinkedAlert(code(rejected), FormUi.fieldErrors(rejected, _.code), "code", format)
    val unrelated = fire(code(form), "invalid", "abc", failed = "typeMismatch")
    assertEquals(form.setInput(_.code, unrelated).errorsOf(_.code), Nil)
    val edited = rejected.setInput(_.code, fire(code(rejected), "input", "abcd"))
    assertEquals(edited.setInput(_.code, normalized).errorsOf(_.code), Nil)
    val blanked = rejected.setInput(_.code, fire(code(rejected), "input", ""))
    for stale <- List(normalized, unrelated) do
      assertEquals(blanked.setInput(_.code, stale), blanked)
    val typedAlias = form.setInput(_.code, Input.Observation("abc"))
    assertEquals(typedAlias.setInput(_.code, normalized).errorsOf(_.code), formatError)
    for replaced <- List(form.setDraft("code", "  abc  "), form.reset) do
      assertEquals(replaced.setInput(_.code, normalized), replaced)
    val beforeRender = fire(code(form), "invalid", "xyz", failed = "typeMismatch")
    val typed = form.setInput(_.code, Input.Observation("xyz"))
    assertEquals(typed.setInput(_.code, beforeRender).errorsOf(_.code), formatError)
    val corrected = rejected.setInput(_.code, fire(code(rejected), "input", "app@example.com"))
    assertEquals(argsOf[Profile](corrected.submit._2).code, "app@example.com")

  test("bound Select keeps absence, invalid choice and valid choice distinct"):
    val choices =
      NonEmptyList.of(SelectOption(Choice.BRL, "Real"), SelectOption(Choice.USD, "Dollar"))
    val form = blank(SavePick).setValue(_.sibling, "keep")
    def html(current: Form[Pick], attrs: List[Attr[Select.Observation[String]]] = Nil) =
      FormUi.select(
        current,
        _.requiredChoice,
        choices,
        required = true,
        onInput = identity[Select.Observation[String]],
        attrs = attrs
      )
    val missing = fire(html(form), "invalid", "", isMissing = true)
    val rejected = form.setSelectInput(_.requiredChoice, missing)
    assertEquals(
      rejected.errorsOf(_.requiredChoice),
      List(ValidationError.Field("requiredChoice", ValidationCode.RequiredFieldMissing))
    )
    assertEquals(rejected.valueOf(_.sibling), "keep")
    assertEquals(rejected.edits.get("requiredChoice"), None)
    val afterReset = form.reset.setSelectInput(_.requiredChoice, missing)
    assertEquals(afterReset.errorsOf(_.requiredChoice), Nil)
    assertLinkedAlert(
      html(rejected),
      FormUi.fieldErrors(rejected, _.requiredChoice),
      "requiredChoice",
      required
    )
    val help = List[Attr[Select.Observation[String]]](
      attribute("aria-describedby", "choice-help"),
      attribute("aria-invalid", "false")
    )
    val described = html(rejected, help).render
    assert(described.contains("aria-describedby=\"choice-help requiredChoice-error\""), described)
    assert(described.contains("aria-invalid=\"true\""), described)
    assert(!described.contains("aria-invalid=\"false\""), described)
    val invalidChoice =
      form.setSelectInput(_.requiredChoice, Select.Observation(Left(SelectError.InvalidSelection)))
    assertEquals(native(html(invalidChoice)).data.on.get("invalid"), None)
    val stillInvalid = invalidChoice.setSelectInput(
      _.requiredChoice,
      Select.Observation.missing(invalidChoice.handle.inputRevisions.current("requiredChoice"))
    )
    assertEquals(
      stillInvalid.errorsOf(_.requiredChoice).map(_.code.value),
      List("INVALID_SELECT_VALUE")
    )
    val corrected =
      stillInvalid.setSelectInput(_.requiredChoice, Select.Observation(Right(Some("USD"))))
    assertEquals(corrected.errorsOf(_.requiredChoice), Nil)
    assertEquals(argsOf[Pick](corrected.submit._2), Pick(Choice.USD, None, "keep"))
    assertEquals(native(html(corrected)).data.on.get("invalid"), None)
    assert(html(corrected, help).render.contains("aria-describedby=\"choice-help\""))
    val caller = HtmlEvent[Tyrian.Event, Select.Observation[String]](
      "invalid",
      _ => Select.Observation(Right(Some("BRL")))
    )
    assertEquals(
      form
        .setSelectInput(_.requiredChoice, fire(html(form, List(caller)), "invalid", "", true))
        .valueOf(_.requiredChoice),
      "BRL"
    )
    val emptyOptional = corrected.setSelectInput(_.optionalChoice, Select.Observation(Right(None)))
    assertEquals(argsOf[Pick](emptyOptional.submit._2).optionalChoice, None)
    val validOptional =
      emptyOptional.setSelectInput(_.optionalChoice, Select.Observation(Right(Some("BRL"))))
    assertEquals(argsOf[Pick](validOptional.submit._2).optionalChoice, Some(Choice.BRL))

  test("standalone and enum Selects keep absence in the model and show required in the control"):
    val wires = List(SelectOption("BRL", "Real"), SelectOption("USD", "Dollar"))
    def html(state: Select.State[String], isRequired: Boolean = true) =
      Select(wires, state, "loose", identity[Select.State[String]], required = isRequired)
    def editor[M](html: Html[M]): Tag[M] = tagOf(html).children match
      case (child: Tag[M] @unchecked) :: _ => child
      case other => fail(s"Expected the select editor first, got $other")
    for state <- List(Right(None), Left(SelectError.InvalidSelection), Right(Some("BRL"))) do
      assertEquals(native(html(state)).data.on.get("invalid"), None)
    assert(!html(Right(None)).render.contains(required))
    assert(html(Left(SelectError.InvalidSelection)).render.contains("Escolha uma das opções"))
    FakeCustomElements.installedDuring {
      val enumSelect = Select.forEnum[Select.State[Choice], Choice](
        Right(None),
        "status",
        identity,
        required = true
      )
      for select <- List(html(Right(None)), html(Right(None), isRequired = false), enumSelect) do
        assertEquals(editor(select).name, "marcel-native-feedback")
    }

  test("wrapped Checkbox and RadioGroupItem keep their click wiring"):
    FakeCustomElements.installedDuring {
      val consent = Checkbox(elemId = "consent", required = true, onClick = Some("toggle"))
      assertEquals(fire(consent, "click", ""), "toggle")
      val radio = RadioGroupItem(
        "plan",
        "pro",
        onClick = Some("pick"),
        attrs = List(attribute("required", ""))
      )
      assertEquals(fire(radio, "click", ""), "pick")
    }

  test("only the Checkbox wrapper is a disabled peer for the Label after it"):
    def classOf(html: Html[Unit]): Option[String] =
      tagOf(html).attributes.collectFirst { case Attribute("class", value) => value }
    assertEquals(
      classOf(Checkbox[Unit](elemId = "consent", disabled = true)),
      Some("peer contents")
    )
    val others = List(
      keyedChild(Input[Unit](Input.Value.empty, "name", disabled = true)),
      RadioGroupItem[Unit]("plan", "pro", disabled = true),
      firstChild(Select[Unit, String](Nil, Right(None), "currency", _ => (), disabled = true))
    )
    for wrapper <- others do assertEquals(classOf(wrapper), Some("contents"))

  test("Date and Month values native editors cannot show stay in text while edited"):
    val june = YearMonth.of(2026, 6)
    val day = LocalDate.of(2026, 6, 1)
    val seeded = blank(SaveCalendar)
      .setValue(_.date, day)
      .setValue(_.month, june)
      .setValue(_.days, built(DateInterval.Inclusive.of(day, day)))
      .setValue(_.months, built(MonthInterval.Inclusive.of(june, june)))
    def date(current: Form[Calendar]) =
      FormUi.date(current, _.date, isRequired = true, onInput = identity[DateInput.Event])
    def month(current: Form[Calendar]) =
      FormUi.month(current, _.month, isRequired = true, onInput = identity[MonthInput.Event])
    assertEquals(typeOf(native(date(seeded))), Some(AttrValue.StringAttrValue("date")))
    val yearZero = seeded.setValue(_.date, LocalDate.of(0, 6, 1))
    assertEquals(typeOf(native(date(yearZero))), text)
    assertEquals(native(date(yearZero)).data.props.get("value"), Some[Any]("0000-06-01"))
    assertEquals(argsOf[Calendar](yearZero.submit._2).date, LocalDate.of(0, 6, 1))
    val provisional = yearZero.setDateInput(_.date, fire(date(yearZero), "input", "0000-06-0"))
    assertEquals(typeOf(native(date(provisional))), text)
    assertEquals(native(date(provisional)).data.props.get("value"), Some[Any]("0000-06-0"))
    val emptied = provisional.setDateInput(_.date, fire(date(provisional), "input", ""))
    assertEquals(typeOf(native(date(emptied))), text)
    val retyped = emptied.setDateInput(_.date, fire(date(emptied), "input", "2026-06-02"))
    assertEquals(typeOf(native(date(retyped))), text)
    val committed = retyped.setDateInput(_.date, fire(date(retyped), "blur", "2026-06-02"))
    assertEquals(typeOf(native(date(committed))), Some(AttrValue.StringAttrValue("date")))
    assertEquals(argsOf[Calendar](committed.submit._2).date, LocalDate.of(2026, 6, 2))
    val serverError = ValidationError.Field(
      "date",
      ValidationCode.DateAfterMaximum,
      ValidationCode.DateAfterMaximum.args("max" -> day)
    )
    val reviewed: Form[Calendar] = retyped.withErrors(List(serverError)).copy(confirmed = true)
    val kept = reviewed.setDateInput(_.date, fire(date(reviewed), "blur", "2026-06-02"))
    assertEquals(typeOf(native(date(kept))), Some(AttrValue.StringAttrValue("date")))
    assertEquals(kept.errorsOf(_.date), List(serverError))
    assertEquals(kept.confirmed, true)
    val cleared = emptied.setDateInput(_.date, fire(date(emptied), "blur", ""))
    assertEquals(typeOf(native(date(cleared))), Some(AttrValue.StringAttrValue("date")))
    assertEquals(cleared.errorsOf(_.date).map(_.code.value), List("REQUIRED_FIELD_MISSING"))
    val pattern = (form: Form[Calendar]) => native(date(form)).data.attrs.get("pattern")
    assertEquals(pattern(provisional), Some(AttrValue.StringAttrValue("(?!)")))
    val impossible = yearZero.setDateInput(_.date, fire(date(yearZero), "input", "2026-02-31"))
    assertEquals(pattern(impossible), Some(AttrValue.StringAttrValue("(?!)")))
    for recovered <- List(yearZero, retyped, emptied, seeded) do
      assertEquals(pattern(recovered), None)
    val bounded = retyped.withDateBounds(_.date, DateBounds(max = Some(day)))
    assertEquals(pattern(bounded), Some(AttrValue.StringAttrValue("(?!)")))
    assertEquals(typeOf(native(date(provisional.reset))), Some(AttrValue.StringAttrValue("date")))
    val malformed = seeded.setDraft(_.date, "2026-13-01")
    assertEquals(typeOf(native(date(malformed))), Some(AttrValue.StringAttrValue("date")))
    val outsideDomain = seeded.setValue(_.date, LocalDate.of(10000, 6, 1))
    val (rejected, effect) = outsideDomain.submit
    assertEquals(effect, PageEffect.None)
    assertEquals(rejected.valueOf(_.date), "+10000-06-01")
    assertEquals(rejected.errorsOf(_.date).map(_.code.value), List("INVALID_DATE"))
    for (value, shown) <- List(
        YearMonth.of(0, 6) -> "0000-06",
        YearMonth.of(-1, 6) -> "-0001-06",
        YearMonth.of(275760, 10) -> "+275760-10",
        YearMonth.of(999999999, 6) -> "+999999999-06"
      )
    do
      val early = seeded.setValue(_.month, value)
      assertEquals(typeOf(native(month(early))), text)
      assertEquals(native(month(early)).data.props.get("value"), Some[Any](shown))
      assertEquals(argsOf[Calendar](early.submit._2).month, value)
    for (value, shown) <- List(
        YearMonth.of(10000, 6) -> "10000-06",
        YearMonth.of(275760, 9) -> "275760-09"
      )
    do
      val extended = seeded.setValue(_.month, value)
      assertEquals(typeOf(native(month(extended))), Some(AttrValue.StringAttrValue("month")))
      assertEquals(native(month(extended)).data.props.get("value"), Some[Any](shown))
      val sent = argsOf[Calendar](extended.submit._2)
      assertEquals(sent.month, value)
      assert(Encoder[Calendar].apply(sent).noSpaces.contains(s"\"+$shown\""))
    val edited = seeded.setMonthInput(
      _.month,
      fire(month(seeded), "input", "10000-07", inputType = "month")
    )
    assertEquals(argsOf[Calendar](edited.submit._2).month, YearMonth.of(10000, 7))
    val monthError = ValidationError.Field("month", ValidationCode.InvalidMonth)
    val reviewedMonth: Form[Calendar] = seeded
      .setValue(_.month, YearMonth.of(10000, 7))
      .withErrors(List(monthError))
      .copy(confirmed = true)
    val repeated = reviewedMonth.setMonthInput(
      _.month,
      fire(month(reviewedMonth), "input", "10000-07", inputType = "month")
    )
    assertEquals(repeated.errorsOf(_.month), List(monthError))
    assertEquals(repeated.confirmed, true)
    assertEquals(repeated.valueOf(_.month), "+10000-07")
    val monthPattern = (form: Form[Calendar]) => native(month(form)).data.attrs.get("pattern")
    val zeroMonth = seeded.setValue(_.month, YearMonth.of(0, 6))
    val impossibleMonth =
      zeroMonth.setMonthInput(_.month, fire(month(zeroMonth), "input", "2026-13"))
    assertEquals(monthPattern(impossibleMonth), Some(AttrValue.StringAttrValue("(?!)")))
    val correctedMonth =
      impossibleMonth.setMonthInput(_.month, fire(month(impossibleMonth), "input", "2026-12"))
    assertEquals(monthPattern(correctedMonth), None)
    val committedMonth =
      correctedMonth.setMonthInput(_.month, fire(month(correctedMonth), "blur", "2026-12"))
    assertEquals(typeOf(native(month(committedMonth))), Some(AttrValue.StringAttrValue("month")))
    val typedExtended =
      zeroMonth.setMonthInput(_.month, fire(month(zeroMonth), "input", "10000-07"))
    val committedExtended =
      typedExtended.setMonthInput(_.month, fire(month(typedExtended), "blur", "10000-07"))
    assertEquals(
      typeOf(native(month(committedExtended))),
      Some(AttrValue.StringAttrValue("month"))
    )
    val reviewedExtended: Form[Calendar] =
      committedExtended.withErrors(List(monthError)).copy(confirmed = true)
    for action <- List("input", "blur") do
      val observed = reviewedExtended.setMonthInput(
        _.month,
        fire(month(reviewedExtended), action, "10000-07", inputType = "month")
      )
      assertEquals(observed.errorsOf(_.month), List(monthError), action)
      assertEquals(observed.confirmed, true, action)
      assertEquals(argsOf[Calendar](observed.submit._2).month, YearMonth.of(10000, 7))

  test("interval endpoints share the text fallback and round-trip signed and unsigned months"):
    val june = YearMonth.of(2026, 6)
    val day = LocalDate.of(2026, 6, 1)
    val seeded = blank(SaveCalendar)
      .setValue(_.date, day)
      .setValue(_.month, june)
      .setValue(_.days, built(DateInterval.Inclusive.of(day, day)))
      .setValue(_.months, built(MonthInterval.Inclusive.of(june, june)))
    def ends[M](html: Html[M]) = controls(vnode(html))
    def days(current: Form[Calendar]) =
      FormUi.dateInterval(current, _.days, "Dias", onInput = identity[DateIntervalInput.Event])
    def months(current: Form[Calendar]) =
      FormUi.monthInterval(current, _.months, "Meses", onInput = identity[MonthIntervalInput.Event])
    val yearZero = built(DateInterval.Inclusive.of(LocalDate.of(0, 6, 1), LocalDate.of(0, 6, 2)))
    val zeroDays = seeded.setValue(_.days, yearZero)
    assertEquals(ends(days(zeroDays)).map(typeOf), List(text, text))
    assertEquals(
      ends(days(zeroDays)).map(_.data.props.get("value")),
      List(Some[Any]("0000-06-01"), Some[Any]("0000-06-02"))
    )
    assertEquals(argsOf[Calendar](zeroDays.submit._2).days, yearZero)
    val negative = built(MonthInterval.Inclusive.of(YearMonth.of(-1, 6), YearMonth.of(-1, 7)))
    val negativeMonths = seeded.setValue(_.months, negative)
    assertEquals(ends(months(negativeMonths)).map(typeOf), List(text, text))
    assertEquals(argsOf[Calendar](negativeMonths.submit._2).months, negative)
    val extended =
      built(MonthInterval.Inclusive.of(YearMonth.of(10000, 6), YearMonth.of(10000, 7)))
    val signed = seeded.setValue(_.months, extended)
    val unsigned = seeded.setDraft("months.start", "10000-06").setDraft("months.last", "10000-07")
    for current <- List(signed, unsigned) do
      assertEquals(
        ends(months(current)).map(_.data.props.get("value")),
        List(Some[Any]("10000-06"), Some[Any]("10000-07"))
      )
      assertEquals(argsOf[Calendar](current.submit._2).months, extended)
