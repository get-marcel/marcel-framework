package marcel.test

import io.circe.{Decoder, Encoder}
import marcel.codec.*
import marcel.core.*
import marcel.forms.*
import marcel.policy.*
import marcel.read.*
import marcel.schema.*
import marcel.values.*
import marcel.page.*
import marcel.effects.Clock
import marcel.i18n.{Catalog, CatalogEntry, I18n, Locale, Messages, TestMessages}
import marcel.ui.{Combobox, Command, FormUi, Input, InputType, SelectOption}
import munit.FunSuite
import org.scalajs.dom
import scala.scalajs.js
import snabbdom.{AttrValue, VNode}
import tyrian.runtime.Rendering
import tyrian.{Event as HtmlEvent, *}

class InputFormSpec extends FunSuite:
  final case class Texts(
      name: MinLengthString[3],
      note: Option[MinLengthString[3]],
      sibling: String
  ) derives MarcelCodec
  final case class Contact(phone: Option[PhoneNumber], sibling: String) derives MarcelCodec

  final case class DefaultText(text: Option[String]) derives MarcelCodec
  object DefaultText:
    given FormSchema[DefaultText] =
      val derived = FormSchema.fromProduct[DefaultText]
      new FormSchema.Impl[DefaultText](
        SchemaForm(
          derived.form.entity.copy(fields =
            derived.form.entity.fields.updated(
              "text",
              FieldDef.Str(required = false, default = Some("Seed"))
            )
          )
        ),
        summon[Decoder[DefaultText]],
        MarcelValidator.none[DefaultText]
      )

  object SaveDefaultText extends CommandSpec[Any, Unit, DefaultText, Unit]:
    def access: AccessRule[Any, Unit, DefaultText, Unit] = AccessRule.public[Any, DefaultText]
    def validate(args: DefaultText, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: DefaultText, db: TypedDb[Any]): List[EventDraft] = Nil

  object Save extends CommandSpec[Any, Unit, Texts, Unit]:
    def access: AccessRule[Any, Unit, Texts, Unit] = AccessRule.public[Any, Texts]
    def validate(args: Texts, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: Texts, db: TypedDb[Any]): List[EventDraft] = Nil

  object SaveContact extends CommandSpec[Any, Unit, Contact, Unit]:
    def access: AccessRule[Any, Unit, Contact, Unit] = AccessRule.public[Any, Contact]
    def validate(args: Contact, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: Contact, db: TypedDb[Any]): List[EventDraft] = Nil

  final case class Profile(
      backupEmail: Option[Email],
      email: Email,
      homepage: Option[UrlString],
      website: UrlString
  ) derives MarcelCodec

  object SaveProfile extends CommandSpec[Any, Unit, Profile, Unit]:
    def access: AccessRule[Any, Unit, Profile, Unit] = AccessRule.public[Any, Profile]
    def validate(args: Profile, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: Profile, db: TypedDb[Any]): List[EventDraft] = Nil

  private val name = FormPath[Texts, MinLengthString[3]]("name")
  private val note = FormPath[Texts, Option[MinLengthString[3]]]("note")
  private val backupEmail = FormPath[Profile, Option[Email]]("backupEmail")
  private val email = FormPath[Profile, Email]("email")
  private val homepage = FormPath[Profile, Option[UrlString]]("homepage")
  private val website = FormPath[Profile, UrlString]("website")

  private def initial(using FormSchema[Texts]): CommandFormHandle[Any, Unit, Texts] =
    Save.form.setValue(_.name, MinLengthString.unsafe[3]("Initial")).setValue(_.sibling, "Valid")

  private def profile(using FormSchema[Profile]): CommandFormHandle[Any, Unit, Profile] =
    SaveProfile.form
      .setValue(_.email, Email.unsafe("ana@example.com"))
      .setValue(_.website, UrlString("https://marcel.dev"))

  override def beforeEach(context: BeforeEach): Unit = I18n.install(Messages.source)
  override def afterEach(context: AfterEach): Unit = I18n.install(Messages.source)

  private def control[A, B](
      form: CommandFormHandle[Any, Unit, A],
      field: FormPath[A, B],
      inputType: InputType = InputType.Text
  )(using FormSchema[A]): Html[Input.Observation] =
    FormUi
      .inputPath(
        form,
        field,
        inputType = inputType,
        elemId = field.name,
        onInput = identity[Input.Observation]
      )
      .setKey("caller")

  private def formatValidity(raw: String): js.Dynamic =
    js.Dynamic.literal(
      valueMissing = raw.isEmpty,
      tooShort = false,
      tooLong = false,
      patternMismatch = raw.nonEmpty,
      typeMismatch = false
    )

  private def nativeTarget(raw: String): js.Dynamic =
    js.Dynamic.literal(
      value = raw,
      validity = formatValidity(raw),
      cloneNode = (() => js.Dynamic.literal(value = "")): js.Function0[js.Dynamic]
    )

  private def observe[M](html: Html[M], raw: String, eventName: String = "input"): M =
    def find(element: Elem[M]): Option[HtmlEvent[Tyrian.Event, M]] =
      element match
        case tag: Tag[M] =>
          tag.attributes
            .collect {
              case event: HtmlEvent[Tyrian.Event, M] @unchecked if event.name == eventName =>
                event
            }
            .lastOption
            .orElse(tag.children.iterator.flatMap(find).nextOption())
        case _ => None
    val event = js.Dynamic
      .literal(target = nativeTarget(raw))
      .asInstanceOf[Tyrian.Event]
    find(html).getOrElse(fail(s"Expected the public $eventName handler")).msg(event)

  private def vnode[M](html: Html[M]): VNode.Element =
    Rendering.toVNode(html.map(_ => ()), (_: Unit) => (), _ => ()) match
      case element: VNode.Element => element
      case other => fail(s"Expected editor wrapper, got $other")

  private def nativeIn(node: VNode): Option[VNode.Element] = node match
    case element: VNode.Element if element.sel == "input" => Some(element)
    case element: VNode.Element => element.children.iterator.flatMap(nativeIn).nextOption()
    case _ => None

  private def native[M](html: Html[M]): VNode.Element =
    nativeIn(vnode(html)).getOrElse(fail("Expected the native input"))

  private def editor[M](html: Html[M]): VNode.Element =
    def hasInputChild(element: VNode.Element): Boolean = element.children.toList.exists {
      case child: VNode.Element => child.sel == "input"
      case _ => false
    }
    def find(node: VNode): Option[VNode.Element] = node match
      case element: VNode.Element if hasInputChild(element) => Some(element)
      case element: VNode.Element => element.children.iterator.flatMap(find).nextOption()
      case _ => None
    find(vnode(html)).getOrElse(fail("Expected the keyed editor around the native input"))

  private def dispatch[M](html: Html[M], eventName: String, event: dom.Event): List[M] =
    val emitted = js.Array[M]()
    val rendered = Rendering.toVNode(
      html,
      message =>
        val _ = emitted.push(message)
      ,
      _ => fail("Unexpected navigation")
    )
    val input = nativeIn(rendered).getOrElse(fail("Expected the native input"))
    val handler =
      input.data.on.getOrElse(eventName, fail(s"Expected a rendered $eventName listener"))
    handler.cbs.foreach(_(event, input))
    emitted.toList

  private def cancelableEvent(raw: String = ""): dom.Event =
    js.Dynamic
      .literal(
        target = nativeTarget(raw),
        defaultPrevented = false,
        preventDefault =
          ((self: js.Dynamic) => self.defaultPrevented = true): js.ThisFunction0[js.Dynamic, Unit],
        stopPropagation = (() => ()): js.Function0[Unit],
        stopImmediatePropagation = (() => ()): js.Function0[Unit]
      )
      .asInstanceOf[dom.Event]

  private def entered[A, B](
      form: CommandFormHandle[Any, Unit, A],
      field: FormPath[A, B],
      raw: String
  )(using FormSchema[A]): CommandFormHandle[Any, Unit, A] =
    form.setInput(field, observe(control(form, field), raw))

  private def nativeInvalid[A, B](
      form: CommandFormHandle[Any, Unit, A],
      field: FormPath[A, B]
  )(using FormSchema[A]): CommandFormHandle[Any, Unit, A] =
    form.setInput(field, observe(control(form, field), form.valueOf(field.name), "invalid"))

  private def commandArgs(effect: PageEffect[?, Any, Unit]): Texts = effect match
    case PageEffect.Command(_, args: Texts, _) => args
    case other => fail(s"Expected exact text command, got $other")

  private def profileArgs(effect: PageEffect[?, Any, Unit]): Profile = effect match
    case PageEffect.Command(_, args: Profile, _) => args
    case other => fail(s"Expected exact profile command, got $other")

  private def profileJson(effect: PageEffect[?, Any, Unit]): String =
    summon[Encoder[Profile]].apply(profileArgs(effect)).noSpaces

  private def requestId(effect: PageEffect[?, Any, Unit]): ClientReqId = effect match
    case PageEffect.Command(_, _, Some(id)) => id
    case other => fail(s"Expected command request identity, got $other")

  test("standalone String value observes edits and encapsulates repeated same-value reset"):
    def render(value: Input.Value): Html[Input.Observation] =
      Input(value, "standalone", onInput = Some(identity[Input.Observation])).setKey("caller")
    val seed = Input.Value.initial("Seed")
    val initialNode = editor(render(seed))
    val edited = seed.updated(observe(render(seed), "Draft"))
    assertEquals(seed.value, "Seed")
    assertEquals(edited.value, "Draft")
    assertEquals(initialNode.data.key, editor(render(edited)).data.key)
    val restored = edited.reset("Seed")
    assertEquals(restored.value, "Seed")
    assert(initialNode.data.key != editor(render(restored)).data.key)
    assertEquals(vnode(render(seed)).data.key, vnode(render(restored)).data.key)
    val repeated = restored.reset("Seed")
    assertEquals(repeated.value, "Seed")
    assert(editor(render(restored)).data.key != editor(render(repeated)).data.key)
    assertEquals(repeated.reset().value, "")
    assertEquals(Input.Value.empty.value, "")
    assertEquals(Input.Value.empty.updated(observe(render(Input.Value.empty), "")).value, "")

  test("rendered text handlers preserve required missing, optional absence and invalid drafts"):
    val missing = entered(initial, name, "")
    val invalid = entered(initial, note, "x")
    assertEquals(invalid.valueOf(note), "x")
    assertEquals(invalid.errorsOf(note), Nil)
    for authorized <- List(false, true) do
      def submit(form: CommandFormHandle[Any, Unit, Texts]) =
        if authorized then form.submit(None, TypedDb.detached[Any](Map.empty), ()) else form.submit
      val (missingForm, missingEffect) = submit(missing)
      assertEquals(missingEffect, PageEffect.None)
      assertEquals(missingForm.errorsOf(name).map(_.code.value), List("REQUIRED_FIELD_MISSING"))
      val (invalidForm, invalidEffect) = submit(invalid)
      assertEquals(invalidEffect, PageEffect.None)
      assertEquals(invalidForm.errorsOf(note).map(_.code.value), List("MIN_LENGTH"))
      assertEquals(commandArgs(submit(initial)._2).note, None)
      val corrected = entered(invalidForm, note, "Correct")
      assertEquals(corrected.errorsOf(note), Nil)
      assertEquals(
        summon[Encoder[Texts]].apply(commandArgs(submit(corrected)._2)).noSpaces,
        "{\"name\":\"Initial\",\"note\":\"Correct\",\"sibling\":\"Valid\"}"
      )

  test("text schema errors remain translated and linked to the native input"):
    I18n.install(
      Messages.of(
        Locale.PtBr,
        Catalog(
          Locale.PtBr,
          Map(
            "Must have at least {min} characters" -> CatalogEntry.Text(
              "Precisa ter pelo menos {min} caracteres"
            )
          ),
          Map.empty
        )
      )
    )
    val rejected = entered(initial, note, "x").submit._1
    val html = control(rejected, note).render
    assert(html.contains("aria-invalid=\"true\""), html)
    assert(html.contains("aria-describedby=\"note-error\""), html)
    val errors = FormUi.fieldErrorsPath(rejected, note, elemId = "note").render
    assert(errors.contains("Precisa ter pelo menos 3 caracteres"), errors)
    assert(errors.contains("id=\"note-error\"") && errors.contains("role=\"alert\""), errors)

  test("coalesced reset and replacement change child identity while caller keys stay stable"):
    val form = initial
    val before = control(form, note)
    val reset = entered(form, note, "Draft").reset.reset
    val after = control(reset, note)
    assertEquals(native(before).data.props.get("value"), Some[Any](""))
    assertEquals(native(after).data.props.get("value"), Some[Any](""))
    assert(native(before).data.key != native(after).data.key)
    assertEquals(vnode(before).data.key, vnode(after).data.key)
    assert(native(after).data.key != native(control(reset.reset, note)).data.key)
    val replaced = entered(form, note, "Draft").setValue(_.note, Option.empty[MinLengthString[3]])
    assertEquals(replaced.valueOf(note), "")
    assert(native(before).data.key != native(control(replaced, note)).data.key)
    assertEquals(
      native(before).data.key,
      native(control(entered(form, note, "Draft"), note)).data.key
    )
    val unrelated = form.setDraft(_.sibling, "Changed")
    assertEquals(native(before).data.key, native(control(unrelated, note)).data.key)
    for effect <- List(
        initial.submit._2,
        initial.submit(None, TypedDb.detached[Any](Map.empty), ())._2
      )
    do assertEquals(commandArgs(effect).note, None)

  test("generic Search and phone helpers share the current form's reset identity"):
    val search = control(initial, note, InputType.Search)
    val searchReset = control(entered(initial, note, "Draft").reset, note, InputType.Search)
    assert(native(search).data.key != native(searchReset).data.key)
    val contact: CommandFormHandle[Any, Unit, Contact] =
      SaveContact.form.setValue(_.sibling, "Valid")
    def phone(form: CommandFormHandle[Any, Unit, Contact]): Html[Input.Observation] =
      FormUi
        .phone(form, _.phone, elemId = "phone", onInput = identity[Input.Observation])
        .setKey("caller")
    val observed = contact.setInput(_.phone, observe(phone(contact), "q"))
    assertEquals(observed.valueOf(_.phone), "q")
    assert(native(phone(contact)).data.key != native(phone(observed.reset)).data.key)
    assertEquals(vnode(phone(contact)).data.key, vnode(phone(observed.reset)).data.key)

  test("unchanged observations retain genuine record validation despite a sibling failure"):
    val derived = FormSchema.fromProduct[Texts]
    val domain = new FormSchema.Impl[Texts](
      derived.form,
      summon[Decoder[Texts]],
      MarcelValidator(args =>
        if args.sibling == "Restricted" && args.note.exists(_.value.length < 8) then
          List(
            ValidationError
              .Field("note", ValidationCode.MinLength, ValidationCode.MinLength.args("min" -> 8))
          )
        else Nil
      )
    )
    val editing = entered(initial(using domain).setValue(_.sibling, "Restricted"), note, "Alpha")
    val rejected = editing.submit(using domain)._1
    assertEquals(rejected.errorsOf(note).map(_.code.value), List("MIN_LENGTH"))
    assert(
      FormUi.fieldErrorsPath(rejected, note).render.contains("Must have at least 8 characters")
    )
    val siblingInvalid = rejected.setDraft(name, "x")
    val unchanged = entered(siblingInvalid, note, "Alpha")
    assertEquals(unchanged.errorsOf(note), rejected.errorsOf(note))
    assertEquals(unchanged.valueOf(name), "x")
    val corrected =
      entered(unchanged.setValue(_.name, MinLengthString.unsafe[3]("Initial")), note, "Alphabet")
    assertEquals(corrected.errorsOf(note), Nil)
    assertEquals(commandArgs(corrected.submit(using domain)._2).note.map(_.value), Some("Alphabet"))

  test("unchanged rendered observations retain server field and form errors"):
    val editing = entered(initial, note, "Alpha")
    val (submitted, effect) = editing.submit
    val rejected = submitted.reject(
      requestId(effect),
      List(
        OperationError.Field("note", "TEXT_RESERVED", TestMessages.text("Text is reserved")),
        OperationError.Form("RETRY_LATER", TestMessages.text("Try later"))
      )
    )
    val unchanged = entered(rejected, note, "Alpha")
    assertEquals(unchanged.errorsOf(note).map(_.code.value), List("TEXT_RESERVED"))
    assertEquals(unchanged.formErrors.map(_.code.value), List("RETRY_LATER"))
    val changed = entered(unchanged, note, "Beta")
    assertEquals(changed.errorsOf(note), Nil)
    assertEquals(changed.formErrors, Nil)
    assertEquals(commandArgs(changed.submit._2).note.map(_.value), Some("Beta"))

  test("observations from a previous render apply to the current confirmed owner"):
    val editing = entered(initial, note, "Alpha")
    val rendered = control(editing, note)
    val (submitted, effect) = editing.submit
    val confirmed = submitted.confirm(requestId(effect))
    assert(confirmed.confirmed)
    val unchanged = confirmed.setInput(note, observe(rendered, "Alpha"))
    assert(unchanged.confirmed)
    assertEquals(unchanged.valueOf(note), "Alpha")
    val changed = unchanged.setInput(note, observe(rendered, "Beta"))
    assert(!changed.confirmed)
    assertEquals(commandArgs(changed.submit._2).note.map(_.value), Some("Beta"))

  test("an empty observation records explicit absence instead of retaining an unedited default"):
    val initial: CommandFormHandle[Any, Unit, DefaultText] = SaveDefaultText.form
    def args(form: CommandFormHandle[Any, Unit, DefaultText]): DefaultText = form.submit._2 match
      case PageEffect.Command(_, result: DefaultText, _) => result
      case other => fail(s"Expected default text command, got $other")
    val rendered =
      FormUi.input(initial, _.text, elemId = "default-text", onInput = identity[Input.Observation])
    val observation = observe(rendered, "")
    val legacy = initial.setDraft("text", "")
    val observed = initial.setInput("text", observation)
    assertEquals(initial.edits.get("text"), None)
    assertEquals(args(initial).text, Some("Seed"))
    assertEquals(args(legacy).text, None)
    assertEquals(observed.edits.get("text"), Some(""))
    assertEquals(args(observed), args(legacy))
    val (submitted, effect) = observed.submit
    val confirmed = submitted.confirm(effect match
      case PageEffect.Command(_, _, Some(id)) => id
      case other => fail(s"Expected confirmation request, got $other"))
    assert(confirmed.setInput("text", observation).confirmed)

  test("a rejected clearOnConfirm submission with nothing to restore keeps typing while pending"):
    val (submitted, effect) = SaveDefaultText.form.clearOnConfirm.submit
    val reqId = effect match
      case PageEffect.Command(_, _, Some(id)) => id
      case other => fail(s"Expected a command with a request id, got $other")
    val typed = submitted.setDraft("text", "Pending")
    val rejected =
      typed.reject(reqId, List(OperationError.Form("REFUSED", TestMessages.text("refused"))))
    assertEquals(rejected.edits, Map("text" -> "Pending"))
    assertEquals(
      rejected.handle.inputRevisions.current("text"),
      typed.handle.inputRevisions.current("text")
    )

  test("Command and Combobox bind query text, native ids and reset identity"):
    val renderers: List[(String, Input.Value => Html[Option[Input.Observation]])] = List(
      "command-query" -> (query =>
        Command[Option[Input.Observation]](
          open = true,
          onClose = None,
          query = query,
          queryId = "command-query",
          onQueryChange = Some.apply
        )(Html.text("Items"))
      ),
      "combobox-query" -> (query =>
        Combobox[Option[Input.Observation], String](
          open = true,
          query = query,
          queryId = "combobox-query",
          selected = None,
          options = List(SelectOption("seed", "Seed")),
          onToggle = None,
          onQueryChange = Some.apply,
          onSelect = _ => None,
          onClose = None
        )
      )
    )
    for (id, render) <- renderers do
      val initial = Input.Value.initial("Seed")
      val before = native(render(initial))
      assertEquals(before.data.attrs.get("id"), Some(AttrValue.StringAttrValue(id)))
      assertEquals(before.data.props.get("value"), Some[Any]("Seed"))
      val observation = observe(render(initial), "Edited").getOrElse(fail("Expected query edit"))
      val edited = initial.updated(observation)
      assertEquals(native(render(edited)).data.props.get("value"), Some[Any]("Edited"))
      assertEquals(editor(render(edited)).data.key, editor(render(initial)).data.key)
      val reset = native(render(edited.reset("Seed")))
      assertEquals(reset.data.attrs.get("id"), before.data.attrs.get("id"))
      assertEquals(reset.data.props.get("value"), Some[Any]("Seed"))
      assert(editor(render(edited.reset("Seed"))).data.key != editor(render(initial)).data.key)

  test("native invalid shows the field's Email or URL failure as a translated linked alert"):
    val portuguese = Messages.of(
      Locale.PtBr,
      Catalog(
        Locale.PtBr,
        Map(
          "Enter a valid email address" -> CatalogEntry.Text("Informe um e-mail válido"),
          "Enter a valid URL" -> CatalogEntry.Text("Informe uma URL válida"),
          "This field is required" -> CatalogEntry.Text("Este campo é obrigatório")
        ),
        Map.empty
      )
    )
    val required = List("This field is required", "Este campo é obrigatório")
    val cases: List[(FormPath[Profile, Any], String, String, List[String])] = List(
      (
        backupEmail,
        "Bia@",
        "INVALID_EMAIL",
        List("Enter a valid email address", "Informe um e-mail válido")
      ),
      (homepage, "marcel.dev", "INVALID_URL", List("Enter a valid URL", "Informe uma URL válida")),
      (email, "", "REQUIRED_FIELD_MISSING", required),
      (website, "", "REQUIRED_FIELD_MISSING", required)
    )
    for (messages, language) <- List(Messages.source, portuguese).zipWithIndex do
      I18n.install(messages)
      for (field, raw, code, copies) <- cases do
        val editing = entered(profile, field, raw)
        assertEquals(editing.errorsOf(field), Nil)
        assert(!native(control(editing, field)).data.attrs.contains("aria-invalid"))
        val validated = nativeInvalid(editing, field)
        assertEquals(validated.valueOf(field.name), raw)
        assertEquals(
          native(control(validated, field)).data.key,
          native(control(editing, field)).data.key
        )
        assertEquals(validated.errorsOf(field).map(_.code.value), List(code))
        val html = control(validated, field).render
        assert(html.contains("aria-invalid=\"true\""), html)
        assert(html.contains(s"aria-describedby=\"${field.name}-error\""), html)
        val alert = FormUi.fieldErrorsPath(validated, field, elemId = field.name).render
        assert(alert.contains(copies(language)), alert)
        assert(alert.contains(s"id=\"${field.name}-error\"") && alert.contains("role=\"alert\""))

  test("native invalid keeps the browser message and yields to a caller invalid listener"):
    type Owned = Either[String, Input.Observation]
    val forward: Input.Observation => Owned = Right(_)
    val callerListener = HtmlEvent[Tyrian.Event, Owned]("invalid", _ => Left("caller check"))
    val editing = entered(profile, backupEmail, "Bia@")
    def rendered(attrs: List[Attr[Owned]]): Html[Owned] =
      FormUi.inputPath(
        editing,
        backupEmail,
        elemId = "backupEmail",
        onInput = forward,
        attrs = attrs
      )
    val nativeEvent = cancelableEvent("Bia@")
    val validated = dispatch(rendered(Nil), "invalid", nativeEvent) match
      case List(Right(observation)) => editing.setInput(backupEmail, observation)
      case other => fail(s"Expected one form validation, got $other")
    assert(!nativeEvent.defaultPrevented)
    assertEquals(validated.valueOf(backupEmail), "Bia@")
    assertEquals(
      validated.errorsOf(backupEmail),
      List(ValidationError.Field("backupEmail", ValidationCode.InvalidEmail))
    )
    val callerEvent = cancelableEvent()
    assertEquals(
      dispatch(rendered(List(callerListener)), "invalid", callerEvent),
      List(Left("caller check"))
    )
    assert(callerEvent.defaultPrevented)

  test("native invalid leaves both submits blocking malformed optional values until corrected"):
    for authorized <- List(false, true) do
      def submit(form: CommandFormHandle[Any, Unit, Profile]) =
        if authorized then form.submit(None, TypedDb.detached[Any](Map.empty), ()) else form.submit
      val callerConstraintOnly = nativeInvalid(entered(profile, backupEmail, ""), backupEmail)
      assertEquals(
        callerConstraintOnly.errorsOf(backupEmail),
        List(ValidationError.Field("backupEmail", ValidationCode.RequiredFieldMissing))
      )
      assertEquals(profileArgs(submit(callerConstraintOnly)._2).backupEmail, None)
      val malformed = nativeInvalid(
        entered(entered(profile, backupEmail, "Bia@"), homepage, "marcel.dev"),
        backupEmail
      )
      assertEquals(malformed.errorsOf(backupEmail).map(_.code.value), List("INVALID_EMAIL"))
      assertEquals(malformed.errorsOf(homepage), Nil)
      val (rejected, effect) = submit(malformed)
      assertEquals(effect, PageEffect.None)
      assertEquals(rejected.errorsOf(backupEmail).map(_.code.value), List("INVALID_EMAIL"))
      assertEquals(rejected.errorsOf(homepage).map(_.code.value), List("INVALID_URL"))
      assert(FormUi.fieldErrorsPath(rejected, homepage).render.contains("Enter a valid URL"))
      val corrected = entered(
        entered(rejected, backupEmail, " Bia@Example.COM "),
        homepage,
        " https://marcel.dev/docs "
      )
      assertEquals(corrected.errorsOf(backupEmail) ++ corrected.errorsOf(homepage), Nil)
      assertEquals(
        profileJson(submit(corrected)._2),
        "{\"backupEmail\":\"bia@example.com\",\"email\":\"ana@example.com\"," +
          "\"homepage\":\"https://marcel.dev/docs\",\"website\":\"https://marcel.dev\"}"
      )

  test("native invalid from an earlier render validates the current owner, not stale text"):
    val malformed = entered(profile, backupEmail, "bia@")
    val earlier = control(malformed, backupEmail)
    val validation = observe(earlier, "stale@example.com", "invalid")
    val siblingEdited =
      entered(malformed, homepage, "https://marcel.dev/docs").setInput(backupEmail, validation)
    assertEquals(siblingEdited.valueOf(backupEmail), "bia@")
    assertEquals(siblingEdited.valueOf(homepage), "https://marcel.dev/docs")
    assertEquals(siblingEdited.errorsOf(backupEmail).map(_.code.value), List("INVALID_EMAIL"))
    assertEquals(native(control(siblingEdited, backupEmail)).data.key, native(earlier).data.key)
    val replacement = malformed.setValue(backupEmail, Some(Email.unsafe("bia@example.com")))
    val replaced = replacement.setInput(backupEmail, validation)
    assertEquals(replaced.valueOf(backupEmail), "bia@example.com")
    assertEquals(replaced.errorsOf(backupEmail), Nil)
    assertEquals(
      native(control(replaced, backupEmail)).data.key,
      native(control(replacement, backupEmail)).data.key
    )
    assert(native(control(replaced, backupEmail)).data.key != native(earlier).data.key)
    assertEquals(
      profileArgs(replaced.submit._2).backupEmail,
      Some(Email.unsafe("bia@example.com"))
    )
    val cleared = malformed.reset
    val reset = cleared.setInput(backupEmail, validation)
    assertEquals(reset.valueOf(backupEmail), "")
    assertEquals(reset.errorsOf(backupEmail), Nil)
    assertEquals(
      native(control(reset, backupEmail)).data.key,
      native(control(cleared, backupEmail)).data.key
    )
    assert(native(control(reset, backupEmail)).data.key != native(earlier).data.key)

  test("native invalid on a valid field retains server field and form rejection"):
    val (submitted, effect) = entered(profile, backupEmail, "bia@example.com").submit
    val rejected = submitted.reject(
      requestId(effect),
      List(
        OperationError.Field("backupEmail", "EMAIL_TAKEN", TestMessages.text("Email is taken")),
        OperationError.Form("RETRY_LATER", TestMessages.text("Try later"))
      )
    )
    val checked = nativeInvalid(rejected, backupEmail)
    assertEquals(checked.errorsOf(backupEmail).map(_.code.value), List("EMAIL_TAKEN"))
    assertEquals(checked.formErrors.map(_.code.value), List("RETRY_LATER"))
    assert(FormUi.fieldErrorsPath(checked, backupEmail).render.contains("Email is taken"))
    val siblingInvalid = nativeInvalid(entered(checked, homepage, "marcel.dev"), homepage)
    val retained = nativeInvalid(siblingInvalid, backupEmail)
    assertEquals(retained.errorsOf(backupEmail).map(_.code.value), List("EMAIL_TAKEN"))
    assertEquals(retained.errorsOf(homepage).map(_.code.value), List("INVALID_URL"))
    val corrected =
      entered(entered(retained, backupEmail, "bea@example.com"), homepage, "https://marcel.dev/x")
    assertEquals(corrected.errorsOf(backupEmail) ++ corrected.errorsOf(homepage), Nil)
    val (sent, sentEffect) = corrected.submit
    assertEquals(
      profileJson(sentEffect),
      "{\"backupEmail\":\"bea@example.com\",\"email\":\"ana@example.com\"," +
        "\"homepage\":\"https://marcel.dev/x\",\"website\":\"https://marcel.dev\"}"
    )
    val confirmed = sent.confirm(requestId(sentEffect))
    assert(confirmed.confirmed)
    assert(nativeInvalid(confirmed, backupEmail).confirmed)

  test("native invalid on a valid field retains record feedback while a sibling is invalid"):
    val derived = FormSchema.fromProduct[Profile]
    given FormSchema[Profile] = new FormSchema.Impl[Profile](
      derived.form,
      summon[Decoder[Profile]],
      MarcelValidator(args =>
        if args.homepage.isDefined && args.backupEmail.isEmpty then
          List(ValidationError.Field("backupEmail", ValidationCode.MustBeNonEmpty))
        else Nil
      )
    )
    val (rejected, effect) = entered(profile, homepage, "https://marcel.dev/docs").submit
    assertEquals(effect, PageEffect.None)
    assertEquals(rejected.errorsOf(backupEmail).map(_.code.value), List("MUST_BE_NON_EMPTY"))
    assert(FormUi.fieldErrorsPath(rejected, backupEmail).render.contains("Must not be empty"))
    val siblingInvalid = nativeInvalid(entered(rejected, website, "marcel.dev"), website)
    assertEquals(siblingInvalid.errorsOf(website).map(_.code.value), List("INVALID_URL"))
    val retained = nativeInvalid(siblingInvalid, backupEmail)
    assertEquals(retained.valueOf(backupEmail), "")
    assertEquals(retained.errorsOf(backupEmail).map(_.code.value), List("MUST_BE_NON_EMPTY"))
    val corrected =
      entered(entered(retained, backupEmail, "bia@example.com"), website, "https://marcel.dev")
    assertEquals(corrected.errorsOf(backupEmail) ++ corrected.errorsOf(website), Nil)
    assertEquals(
      profileJson(corrected.submit._2),
      "{\"backupEmail\":\"bia@example.com\",\"email\":\"ana@example.com\"," +
        "\"homepage\":\"https://marcel.dev/docs\",\"website\":\"https://marcel.dev\"}"
    )
