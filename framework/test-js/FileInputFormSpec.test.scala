package marcel.test

import io.circe.{Encoder, Json}
import io.circe.parser.parse
import marcel.codec.*
import marcel.core.*
import marcel.forms.*
import marcel.policy.*
import marcel.read.*
import marcel.schema.*
import marcel.page.*
import marcel.effects.Clock
import marcel.i18n.{Catalog, CatalogEntry, I18n, Locale, Messages, TestMessages}
import marcel.ui.{FileInput, FormUi}
import munit.FunSuite
import scala.scalajs.js
import tyrian.{Event as HtmlEvent, *}

class FileInputFormSpec extends FunSuite:
  final case class Files(file: FileContent, optionalFile: Option[FileContent], sibling: String)
      derives MarcelCodec
  object Files:
    given MarcelValidator[Files] = MarcelValidator(value =>
      value.sibling match
        case "Domain" => List(ValidationError.Field("file", ValidationCode.InvalidForm))
        case "WrongType" => List(ValidationError.Field("optionalFile", ValidationCode.TypeMismatch))
        case _ => Nil
    )

  object Save extends CommandSpec[Any, Unit, Files, Unit]:
    def access: AccessRule[Any, Unit, Files, Unit] = AccessRule.public[Any, Files]
    def validate(args: Files, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: Files, db: TypedDb[Any]): List[EventDraft] = Nil
    override def whenRejectedShows(args: Files, rejection: Rejection[Files]) =
      rejection.at(_.sibling, _.file)

  private val required = FormPath[Files, FileContent]("file")
  private val optional = FormPath[Files, Option[FileContent]]("optionalFile")
  private val binary =
    FileContent("binary.bin", Some("application/octet-stream"), Vector[Byte](-128, -1, 0, 1, 127))
  private val other = FileContent("other.bin", None, Vector[Byte](3, 2, 1))

  override def beforeEach(context: BeforeEach): Unit = I18n.install(
    Messages.of(
      Locale.PtBr,
      Catalog(
        Locale.PtBr,
        Map(
          "This field is required" -> CatalogEntry.Text("Campo obrigatório ausente"),
          "Wait for the selected file to finish reading." -> CatalogEntry.Text(
            "Aguarde a leitura do arquivo selecionado."
          ),
          "The selected file could not be read. Select it again." -> CatalogEntry.Text(
            "Não foi possível ler o arquivo. Selecione-o novamente."
          ),
          "The form has errors" -> CatalogEntry.Text("O formulário contém erros.")
        ),
        Map.empty
      )
    )
  )
  override def afterEach(context: AfterEach): Unit = I18n.install(Messages.source)

  private def initial: CommandFormHandle[Any, Unit, Files] = Save.form
    .withFileInput(_.file)
    .withFileInput(_.optionalFile)
    .setValue(_.file, binary)
    .setValue(_.sibling, "Valid")

  // Native validity and FileReader delivery require a real browser.
  private def withWidgetEnvironment[A](body: => A): A =
    val global = js.Dynamic.global.globalThis
    val keys = List("HTMLElement", "window")
    val saved = keys.map(key => key -> global.selectDynamic(key))
    FakeCustomElements.install()
    try body
    finally
      saved.foreach { case (key, value) =>
        if js.isUndefined(value) then js.special.delete(global, key)
        else global.updateDynamic(key)(value)
      }

  private def widget[M](html: Html[M]): Tag[M] =
    def find(element: Elem[M]): Option[Tag[M]] = element match
      case tag: Tag[M] if tag.attributes.exists {
            case Attribute("props", _) => true; case _ => false
          } =>
        Some(tag)
      case tag: Tag[M] => tag.children.iterator.flatMap(find).nextOption()
      case _ => None
    find(html).getOrElse(fail("Missing native file owner"))

  private def props[M](html: Html[M]): Json =
    val encoded = widget(html).attributes
      .collectFirst { case Attribute("props", value) => value }
      .getOrElse(fail("Missing widget props"))
    parse(encoded).fold(error => fail(error.message), identity)

  private def owner[M](html: Html[M]): String =
    props(html).hcursor.get[String]("owner").fold(error => fail(error.message), identity)

  private def delivered[M](html: Html[M], event: FileInput.Event): M =
    val handler = widget(html).attributes
      .collectFirst {
        case value: HtmlEvent[Tyrian.Event, M] @unchecked if value.name == "marcel-widget-event" =>
          value
      }
      .getOrElse(fail("Missing native event binding"))
    val detail = summon[Encoder[FileInput.Event]].apply(event).noSpaces
    handler.msg(js.Dynamic.literal(detail = detail).asInstanceOf[Tyrian.Event])

  private def control(
      form: CommandFormHandle[Any, Unit, Files],
      field: FormPath[Files, FileContent | Option[FileContent]]
  ): Html[FileInput.Event] =
    withWidgetEnvironment(FormUi.filePath(form, field, onChange = identity, elemId = field.name))

  private def changed(
      form: CommandFormHandle[Any, Unit, Files],
      field: FormPath[Files, FileContent | Option[FileContent]]
  ): CommandFormHandle[Any, Unit, Files] =
    form.updateFileInput(field, delivered(control(form, field), FileInput.Event.Changed(1)))

  private def completed(
      form: CommandFormHandle[Any, Unit, Files],
      field: FormPath[Files, FileContent | Option[FileContent]],
      content: FileContent
  ): CommandFormHandle[Any, Unit, Files] =
    val rendered = control(form, field)
    form.updateFileInput(field, delivered(rendered, FileInput.Event.Read(owner(rendered), content)))

  private def submit(form: CommandFormHandle[Any, Unit, Files], withActor: Boolean) =
    if withActor then form.submit(None, TypedDb.detached[Any](Map.empty), ()) else form.submit

  private def args(effect: PageEffect[Nothing, Any, Unit]): Files = effect match
    case PageEffect.Command(_, value: Files, _) => value
    case value => fail(s"Expected exact file command, got $value")

  test("standalone initialization, equal-value reset and clear are distinct owner operations"):
    val initialState = FileInput.State.initial(Some(binary))
    val reset = initialState.reset(Some(binary))
    assertEquals(reset.result(true), Right(Some(binary)))
    withWidgetEnvironment {
      def html(state: FileInput.State) =
        FileInput(state, "file", identity[FileInput.Event]).setKey("caller")
      assertNotEquals(widget(html(initialState)).key, widget(html(reset)).key)
      assertEquals(
        html(initialState).asInstanceOf[Tag[FileInput.Event]].key,
        html(reset).asInstanceOf[Tag[FileInput.Event]].key
      )
    }
    assertEquals(reset.reset().result(true), Left(FileInputError.Missing))
    assertEquals(reset.reset().result(false), Right(None))

  test("standalone feedback is derived from current result and validates without changing owner"):
    withWidgetEnvironment {
      val empty = FileInput.State.empty
      val before = FileInput(empty, "file", identity[FileInput.Event], isRequired = true)
      val checked = empty.validate
      val after = FileInput(checked, "file", identity[FileInput.Event], isRequired = true)
      assertEquals(owner(before), owner(after))
      assertEquals(
        props(after).hcursor.get[List[String]]("errors"),
        Right(List("Campo obrigatório ausente"))
      )
      val reading = checked.updated(delivered(after, FileInput.Event.Changed(1)))
      assertEquals(reading.result(false), Left(FileInputError.Reading))
      val quiet = FileInput(reading, "file", identity[FileInput.Event])
      assertEquals(props(quiet).hcursor.get[List[String]]("errors"), Right(Nil))
      val validated = reading.validate
      val rendered = FileInput(validated, "file", identity[FileInput.Event])
      val rejected = validated.updated(
        delivered(rendered, FileInput.Event.ReadFailed(owner(rendered), FileInputError.Unreadable))
      )
      assertEquals(rejected.result(false), Left(FileInputError.Unreadable))
      assertEquals(
        props(FileInput(rejected, "file", identity[FileInput.Event])).hcursor
          .get[List[String]]("errors"),
        Right(List("Não foi possível ler o arquivo. Selecione-o novamente."))
      )
    }

  test("both submit routes distinguish required absence, optional absence and binary content"):
    for withActor <- List(false, true) do
      val missing: CommandFormHandle[Any, Unit, Files] =
        Save.form.withFileInput(_.file).withFileInput(_.optionalFile).setValue(_.sibling, "Valid")
      val (invalid, blocked) = submit(missing, withActor)
      assertEquals(blocked, PageEffect.None)
      assertEquals(invalid.errorsOf(_.file).map(_.code), List(ValidationCode.RequiredFieldMissing))
      assertEquals(args(submit(initial, withActor)._2), Files(binary, None, "Valid"))
      val empty = FileContent("empty.txt", None, Vector.empty)
      assertEquals(
        args(submit(initial.setValue(_.optionalFile, Some(empty)), withActor)._2),
        Files(binary, Some(empty), "Valid")
      )

  test(
    "pending and unreadable optional selection block both routes after clearErrors or withErrors"
  ):
    val reading = changed(initial.setValue(_.optionalFile, Some(other)), optional)
    val rendered = control(reading, optional)
    val failure =
      delivered(rendered, FileInput.Event.ReadFailed(owner(rendered), FileInputError.Unreadable))
    val failed = reading.updateFileInput(optional, failure)
    for withActor <- List(false, true); form <- List(reading.clearErrors, failed.withErrors(Nil)) do
      assertEquals(submit(form, withActor)._2, PageEffect.None)
    assertEquals(
      reading.parse.left.toOption.toList.flatten.map(_.code),
      List(ValidationCode.FileReading)
    )
    assertEquals(
      failed.parse.left.toOption.toList.flatten.map(_.code),
      List(ValidationCode.FileUnreadable)
    )
    assertEquals(
      args(completed(changed(failed, optional), optional, other).submit._2),
      Files(binary, Some(other), "Valid")
    )

  test("repeated registration preserves an in-flight read and its rejected result and feedback"):
    val reading = changed(initial, optional)
    assert(reading.withFileInput(_.optionalFile) eq reading)
    val ready = completed(reading.withFileInput(optional), optional, other)
    assertEquals(args(ready.submit._2).optionalFile, Some(other))
    val retry = changed(ready, optional)
    val rendered = control(retry, optional)
    val failed = retry
      .updateFileInput(
        optional,
        delivered(rendered, FileInput.Event.ReadFailed(owner(rendered), FileInputError.Unreadable))
      )
      .validate
    assert(failed.withFileInput(optional) eq failed)
    assertEquals(
      failed.withFileInput(optional).errorsOf(optional).map(_.code),
      List(ValidationCode.FileUnreadable)
    )
    assertEquals(failed.withFileInput(optional).submit._2, PageEffect.None)

  test("old render read completions cannot overwrite a reset, replacement or newer selection"):
    val reading = changed(initial, optional)
    val rendered = control(reading, optional)
    val old = delivered(rendered, FileInput.Event.Read(owner(rendered), other))
    val reset = reading.reset
      .updateFileInput(optional, old)
      .setValue(_.file, binary)
      .setValue(_.sibling, "Valid")
    assertEquals(args(reset.submit._2).optionalFile, None)
    val replaced = reading.setValue(_.optionalFile, Some(binary)).updateFileInput(optional, old)
    assertEquals(args(replaced.submit._2).optionalFile, Some(binary))
    val newer = changed(reading, optional).updateFileInput(optional, old)
    assertEquals(newer.submit._2, PageEffect.None)
    assertEquals(args(completed(newer, optional, binary).submit._2).optionalFile, Some(binary))

  test("clear and generic setters share the current form owner and never drop supplied content"):
    val before = initial.setValue(_.optionalFile, Some(other))
    val cleared =
      before.updateFileInput(optional, delivered(control(before, optional), FileInput.Event.Clear))
    val replaced = cleared.setValue(_.optionalFile, Some(binary))
    assertEquals(args(replaced.submit._2), Files(binary, Some(binary), "Valid"))
    val encoded = FileContent.jsonText(other)
    assertEquals(args(replaced.setDraft(optional, encoded).submit._2).optionalFile, Some(other))
    val invalid = replaced.setDraft(optional, "invalid file json")
    assertEquals(invalid.submit._2, PageEffect.None)
    assertEquals(
      invalid.parse.left.toOption.toList.flatten.map(_.code),
      List(ValidationCode.TypeMismatch)
    )

  test("registration preserves distinct current and initial values; reset restores the seed"):
    val seed = FileContent.jsonText(binary)
    val live = FileContent.jsonText(other)
    val form = CommandFormHandle[Any, Unit, Files](
      Save,
      FormHandle[Files](
        edits = Map("file" -> live, "optionalFile" -> live, "sibling" -> "Live"),
        defaultDrafts = Map("file" -> seed, "optionalFile" -> seed, "sibling" -> "Seed"),
        locale = Locale.PtBr
      )
    ).withFileInput(required).withFileInput(optional)
    assertEquals(args(form.submit._2), Files(other, Some(other), "Live"))
    assertEquals(args(form.reset.reset.submit._2), Files(binary, Some(binary), "Seed"))

  test("eager pending clear, rejection rollback and confirmation retain sibling semantics"):
    val form = initial.setValue(_.optionalFile, Some(other)).clearOnConfirm
    val (pending, effect) = form.submit
    val request = effect match
      case PageEffect.Command(_, _, Some(value)) => value
      case value => fail(s"Expected request identity: $value")
    assertEquals(pending.edits, Map.empty[String, String])
    assert(pending.submitting)
    val restored = pending.reject(request, Nil)
    assertEquals(args(restored.submit._2), Files(binary, Some(other), "Valid"))
    val confirmed = pending.confirm(request)
    assertEquals(confirmed.edits, Map.empty[String, String])
    assertEquals(confirmed.submit._2, PageEffect.None)

  test("valid native checks retain unchanged External and command-domain feedback"):
    val feedback = initial.withErrors(
      List(
        ValidationError.Field("file", ValidationCode.InvalidForm),
        ValidationError.Field("sibling", ValidationCode.InvalidForm)
      )
    )
    val validated = feedback.updateFileInput(
      required,
      delivered(control(feedback, required), FileInput.Event.Validate)
    )
    assertEquals(validated.errors, feedback.errors)
    val domain = initial.setValue(_.sibling, "Domain").validate
    val unchanged = domain.updateFileInput(
      required,
      delivered(control(domain, required), FileInput.Event.Validate)
    )
    assertEquals(unchanged.errorsOf(required).map(_.code), List(ValidationCode.InvalidForm))
    assertEquals(
      props(control(unchanged, required)).hcursor.get[List[String]]("errors"),
      Right(List("O formulário contém erros."))
    )
    for withActor <- List(false, true) do
      assertEquals(submit(unchanged, withActor)._2, PageEffect.None)

  test("a native failure cannot erase genuine domain feedback with the same primitive code"):
    val reading = changed(initial.setValue(_.sibling, "WrongType"), optional)
    assertEquals(
      reading.parse.left.toOption.toList.flatten.map(_.code),
      List(ValidationCode.FileReading, ValidationCode.TypeMismatch)
    )
    assertEquals(
      reading.validate.errorsOf(optional).map(_.code),
      List(ValidationCode.FileReading, ValidationCode.TypeMismatch)
    )

  test("validated pending reads keep current translated feedback after completion"):
    for field <- List(required, optional); validation <- List("blur", "submit", "authorized") do
      val reading = changed(initial, field)
      val validated = validation match
        case "blur" =>
          reading.updateFileInput(
            field,
            delivered(control(reading, field), FileInput.Event.Validate)
          )
        case "submit" => submit(reading, false)._1
        case _ => submit(reading, true)._1
      assertEquals(validated.errorsOf(field), List(FileInputError.Reading.atField(field.name)))
      val rendered = control(validated, field)
      val failed = validated.updateFileInput(
        field,
        delivered(rendered, FileInput.Event.ReadFailed(owner(rendered), FileInputError.Unreadable))
      )
      assertEquals(failed.errorsOf(field), List(FileInputError.Unreadable.atField(field.name)))
      assertEquals(failed.errors.get(field.name), Some(failed.errorsOf(field)))
      assertEquals(
        props(control(failed, field)).hcursor.get[List[String]]("errors"),
        Right(List("Não foi possível ler o arquivo. Selecione-o novamente."))
      )
      assertEquals(
        failed.parse.left.toOption.toList.flatten,
        List(FileInputError.Unreadable.atField(field.name))
      )
      for withActor <- List(false, true) do
        assertEquals(submit(failed, withActor)._2, PageEffect.None)
      val cleared = validated.clearErrors
      val clearedControl = control(cleared, field)
      val quietFailure = cleared.updateFileInput(
        field,
        delivered(
          clearedControl,
          FileInput.Event.ReadFailed(owner(clearedControl), FileInputError.Unreadable)
        )
      )
      assertEquals(quietFailure.errorsOf(field), Nil)
      assertEquals(
        quietFailure.parse.left.toOption.toList.flatten,
        List(FileInputError.Unreadable.atField(field.name))
      )
      val ready = completed(validated, field, other)
      assertEquals(ready.errorsOf(field), Nil)
      assertEquals(props(control(ready, field)).hcursor.get[List[String]]("errors"), Right(Nil))
      val expected =
        if field == required then Files(other, None, "Valid")
        else Files(binary, Some(other), "Valid")
      for withActor <- List(false, true) do
        assertEquals(args(submit(ready, withActor)._2), expected)
      val quiet = completed(changed(failed.clearErrors, field), field, other)
      assertEquals(quiet.errorsOf(field), Nil)

  test("a file that another field speaks for only describes itself with the message"):
    val (sent, _) = submit(initial, false)
    val refused = sent.reject(
      sent.lastReqId.get,
      List(OperationError.Form("FULL", TestMessages.text("No room.")))
    )
    def drawn(form: CommandFormHandle[Any, Unit, Files]) =
      val cursor = props(control(form, required)).hcursor
      (cursor.get[List[String]]("errors"), cursor.get[List[String]]("silentErrors"))
    assertEquals(drawn(refused), (Right(Nil), Right(List("No room."))))
    val moved = refused.unshown(refused.fieldRefusal.get, Set("sibling"))
    assertEquals(drawn(moved), (Right(List("No room.")), Right(Nil)))

  test("a refused file that the page does not show needs a notice"):
    val (refused, _) = submit(initial.updateFileInput(required, FileInput.Event.Clear), false)
    val unshown =
      FieldRefusals.UnshownFields(refused.fieldRefusal.get, Set("file"), isFirstDrawing = true)
    assertEquals((unshown.isNoneShown, unshown.hasUncustomized), (true, true))

  test(
    "unchanged file blur preserves structured Record and External feedback with an invalid sibling"
  ):
    val domain = initial.setValue(_.sibling, "Domain").validate
    val external = ValidationError.Field("file", ValidationCode.TypeMismatch)
    for (feedback, origin, error) <- List(
        (domain, FormErrorOrigin.Record, ValidationError.Field("file", ValidationCode.InvalidForm)),
        (initial.withErrors(List(external)), FormErrorOrigin.External, external)
      )
    do
      val invalidSibling = feedback.setDraft(_.sibling, "")
      val once = invalidSibling.updateFileInput(
        required,
        delivered(control(invalidSibling, required), FileInput.Event.Validate)
      )
      val twice =
        once.updateFileInput(required, delivered(control(once, required), FileInput.Event.Validate))
      assertEquals(twice.errorsOf(required), List(error))
      assertEquals(twice.handle.errorOrigins.get("file"), Some(origin))
      assertEquals(
        twice.parse.left.toOption.toList.flatten.map(_.code),
        List(ValidationCode.RequiredFieldMissing)
      )
      assertEquals(submit(twice, false)._2, PageEffect.None)
      assertEquals(submit(twice, true)._2, PageEffect.None)

    val externalAgainstDomain = initial.setValue(_.sibling, "Domain").withErrors(List(external))
    val checked = externalAgainstDomain.updateFileInput(
      required,
      delivered(control(externalAgainstDomain, required), FileInput.Event.Validate)
    )
    assertEquals(checked.errorsOf(required), List(external))
    assertEquals(checked.handle.errorOrigins.get("file"), Some(FormErrorOrigin.External))
