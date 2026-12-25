package marcel.test

import io.circe.Decoder
import java.time.LocalDate
import java.util.concurrent.atomic.AtomicInteger
import marcel.codec.*
import marcel.core.*
import marcel.forms.*
import marcel.policy.*
import marcel.read.*
import marcel.schema.*
import marcel.page.*
import marcel.effects.Clock
import marcel.i18n.{Catalog, CatalogEntry, I18n, Locale, Messages}
import marcel.ui.{DateInput, FormUi}
import munit.FunSuite
import scala.scalajs.js
import snabbdom.VNode
import tyrian.runtime.Rendering
import tyrian.{Event as HtmlEvent, *}
import marcel.i18n.TestMessages

class DateFormUiSpec extends FunSuite:
  final case class Dates(requiredDate: LocalDate, optionalDate: Option[LocalDate])
      derives MarcelCodec

  object SaveDates extends CommandSpec[Any, Unit, Dates, Unit]:
    def access: AccessRule[Any, Unit, Dates, Unit] = AccessRule.public[Any, Dates]
    def validate(args: Dates, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: Dates, db: TypedDb[Any]): List[EventDraft] = Nil

  override def beforeEach(context: BeforeEach): Unit =
    I18n.install(Messages.source)

  // Native validity and browser event ordering require a real browser.
  private def syntheticNativeEvent(
      html: Html[DateInput.Event],
      name: String,
      raw: String,
      hasBadInput: Boolean,
      key: String = ""
  ): DateInput.Event =
    def handler(element: Elem[DateInput.Event]): Option[HtmlEvent[Tyrian.Event, DateInput.Event]] =
      element match
        case tag: Tag[DateInput.Event] =>
          tag.attributes
            .collectFirst {
              case event: HtmlEvent[Tyrian.Event, DateInput.Event] @unchecked
                  if event.name == name =>
                event
            }
            .orElse(tag.children.iterator.flatMap(handler).nextOption())
        case _ => None
    val target = js.Dynamic.literal(
      value = raw,
      validity = js.Dynamic.literal(badInput = hasBadInput)
    )
    target.updateDynamic("type")("date")
    val event = js.Dynamic
      .literal(
        target = target,
        key = key,
        isComposing = false,
        ctrlKey = false,
        metaKey = false,
        altKey = false
      )
      .asInstanceOf[Tyrian.Event]
    handler(html).getOrElse(fail(s"DateInput must bind $name")).msg(event)

  private def dateControl(
      form: CommandFormHandle[?, ?, Dates],
      field: FormPath[Dates, LocalDate | Option[LocalDate]]
  )(using FormSchema[Dates]): Html[DateInput.Event] =
    FormUi.datePath[DateInput.Event, Dates](form, field, onInput = identity)

  test("date parsing distinguishes absence, impossible dates, and strict ISO dates"):
    assertEquals(DateInput.parse(""), Right(None))
    assertEquals(DateInput.parse("2026-02-30"), Left(DateDraftError.Invalid))
    assertEquals(DateInput.parse("13/05/2026"), Left(DateDraftError.Invalid))
    assertEquals(DateInput.parse("+2026-05-21"), Left(DateDraftError.Invalid))
    assertEquals(
      DateInput.parse("2026-05-21"),
      Right(Some(LocalDate.of(2026, 5, 21)))
    )

  test("a standalone stored draft is revalidated against current bounds"):
    val date = LocalDate.of(2026, 5, 21)
    val draft = DateDraft.fromValue(Some(date))

    assertEquals(draft.parse(), Right(Some(date)))
    assertEquals(
      draft.parse(DateBounds(min = Some(date.plusDays(1)))),
      Left(DateDraftError.BeforeMinimum(date.plusDays(1)))
    )

  test("standalone events update the current state and ignore an old callback"):
    val invalid = DateDraft.fromNative("", hasBadInput = true)
    val current = DateInput.State.empty.updated(DateInput.Event.Edited(invalid))
    assertEquals(current.draft, invalid)
    assertEquals(current.shouldValidate, false)
    assertEquals(current.updated(DateInput.Event.Ignored), current)
    val validated = current.updated(DateInput.Event.Validated(invalid))
    assertEquals(validated.shouldValidate, true)
    val cleared = validated.updated(DateInput.Event.Edited(DateDraft.empty))
    assertEquals(cleared, DateInput.State.empty)

  test("native Date handlers retain bad input through Enter and preserve the specific error"):
    val requiredPath: FormPath[Dates, LocalDate | Option[LocalDate]] = FormPath("requiredDate")
    val optionalPath: FormPath[Dates, LocalDate | Option[LocalDate]] = FormPath("optionalDate")
    val empty = SaveDates.form
    val partial = syntheticNativeEvent(dateControl(empty, requiredPath), "keyup", "", true, "1")
    val editing = empty.setDateInput(requiredPath, partial)
    assertEquals(editing.errorsOf(requiredPath), Nil)
    val enter =
      syntheticNativeEvent(dateControl(editing, requiredPath), "keydown", "", true, "Enter")
    val committed = editing.setDateInput(requiredPath, enter)
    assertEquals(committed.errorsOf(requiredPath).map(_.code.value), List("INVALID_DATE"))
    assertEquals(committed.submit._2, PageEffect.None)
    assertEquals(
      committed.submit(None, TypedDb.detached[Nothing](Map.empty), ())._2,
      PageEffect.None
    )
    val requiredHtml = dateControl(committed, requiredPath).render
    val requiredErrors = FormUi
      .fieldErrorsPath[DateInput.Event, Dates, LocalDate](
        committed,
        FormPath("requiredDate")
      )
      .render
    assert(requiredHtml.contains("aria-invalid=\"true\""), requiredHtml)
    assert(requiredHtml.contains("aria-describedby=\"requiredDate-error\""), requiredHtml)
    assert(requiredErrors.contains("Enter a valid date"), requiredErrors)

    val filled = empty.setValue(_.requiredDate, LocalDate.of(2026, 6, 14))
    val optionalPartial =
      syntheticNativeEvent(dateControl(filled, optionalPath), "keyup", "", true, "1")
    val optionalEditing = filled.setDateInput(optionalPath, optionalPartial)
    assertEquals(optionalEditing.errorsOf(optionalPath), Nil)
    val optionalEnter =
      syntheticNativeEvent(dateControl(optionalEditing, optionalPath), "keydown", "", true, "Enter")
    val optionalCommitted = optionalEditing.setDateInput(optionalPath, optionalEnter)
    assertEquals(optionalCommitted.errorsOf(optionalPath).map(_.code.value), List("INVALID_DATE"))
    assertEquals(optionalCommitted.submit._2, PageEffect.None)
    assertEquals(
      optionalCommitted.submit(None, TypedDb.detached[Nothing](Map.empty), ())._2,
      PageEffect.None
    )

  test("blur validates a partial Date and an unchanged key cannot overwrite newer input"):
    val optionalPath: FormPath[Dates, LocalDate | Option[LocalDate]] = FormPath("optionalDate")
    val initial = SaveDates.form.setValue(_.requiredDate, LocalDate.of(2026, 6, 14))
    val oldControl = dateControl(initial, optionalPath)
    val ignored = syntheticNativeEvent(oldControl, "keydown", "", false, "ArrowLeft")
    val partial = syntheticNativeEvent(oldControl, "keyup", "", true, "1")
    val editing = initial.setDateInput(optionalPath, partial)
    assertEquals(editing.setDateInput(optionalPath, ignored), editing)
    val blurred = editing.setDateInput(
      optionalPath,
      syntheticNativeEvent(dateControl(editing, optionalPath), "blur", "", true)
    )
    assertEquals(blurred.errorsOf(optionalPath).map(_.code.value), List("INVALID_DATE"))
    val cleared = blurred.setDateInput(
      optionalPath,
      syntheticNativeEvent(dateControl(blurred, optionalPath), "keyup", "", false, "Backspace")
    )
    assertEquals(cleared.errorsOf(optionalPath), Nil)
    cleared.submit._2 match
      case PageEffect.Command(_, args: Dates, _) =>
        assertEquals(args, Dates(LocalDate.of(2026, 6, 14), None))
      case other => fail(s"expected an exact optional absence, got $other")

  test("unchanged native Date observations retain external field feedback"):
    val optionalPath: FormPath[Dates, LocalDate | Option[LocalDate]] = FormPath("optionalDate")
    val date = LocalDate.of(2026, 6, 15)
    val initial = SaveDates.form
      .setValue(_.requiredDate, LocalDate.of(2026, 6, 14))
      .setValue(_.optionalDate, Some(date))
    val external = ValidationError.Field("optionalDate", ValidationCode.InvalidDate)
    val rejected = initial.withErrors(List(external))
    val control = dateControl(rejected, optionalPath)
    val ignored = syntheticNativeEvent(control, "keydown", date.toString, false, "ArrowLeft")
    val unchanged = syntheticNativeEvent(control, "keyup", date.toString, false, "ArrowUp")
    val blur = syntheticNativeEvent(control, "blur", date.toString, false)
    val after = rejected
      .setDateInput(optionalPath, ignored)
      .setDateInput(optionalPath, unchanged)
      .setDateInput(optionalPath, blur)
    assertEquals(after.errorsOf(optionalPath), List(external))
    val corrected = after.setDateInput(
      optionalPath,
      syntheticNativeEvent(control, "input", "2026-06-16", false)
    )
    assertEquals(corrected.errorsOf(optionalPath), Nil)

  test("Date schema default is visible and reset restores it after native partial editing"):
    val derived = FormSchema.fromProduct[Dates]
    given FormSchema[Dates] = new FormSchema.Impl[Dates](
      SchemaForm(
        derived.form.entity.copy(fields =
          derived.form.entity.fields.updated(
            "optionalDate",
            FieldDef.DateOnly(required = false, default = Some("2026-06-18"))
          )
        )
      ),
      summon[Decoder[Dates]],
      MarcelValidator.none[Dates]
    )
    val optionalPath: FormPath[Dates, LocalDate | Option[LocalDate]] = FormPath("optionalDate")
    val initial = SaveDates.form.setValue(_.requiredDate, LocalDate.of(2026, 6, 14))
    val initialHtml = dateControl(initial, optionalPath).render
    assert(initialHtml.contains("value=\"2026-06-18\""), initialHtml)
    assertEquals(
      initial.parse,
      Right(Dates(LocalDate.of(2026, 6, 14), Some(LocalDate.of(2026, 6, 18))))
    )

    val partial = initial.setDateInput(
      optionalPath,
      syntheticNativeEvent(dateControl(initial, optionalPath), "keyup", "", true, "1")
    )
    assertEquals(partial.errorsOf(optionalPath).map(_.code.value), Nil)
    val submitted = partial.submit
    assertEquals(submitted._2, PageEffect.None)
    assertEquals(submitted._1.errorsOf(optionalPath).map(_.code.value), List("INVALID_DATE"))
    val reset = partial.reset.setValue(_.requiredDate, LocalDate.of(2026, 6, 14))
    val resetHtml = dateControl(reset, optionalPath).render
    assert(resetHtml.contains("value=\"2026-06-18\""), resetHtml)
    assertEquals(
      reset.parse,
      Right(Dates(LocalDate.of(2026, 6, 14), Some(LocalDate.of(2026, 6, 18))))
    )

    val cleared = reset.setDateInput(
      optionalPath,
      syntheticNativeEvent(dateControl(reset, optionalPath), "keyup", "", false, "Backspace")
    )
    assertEquals(cleared.valueOf(optionalPath), "")
    assertEquals(cleared.parse, Right(Dates(LocalDate.of(2026, 6, 14), None)))
    val clearedHtml = dateControl(cleared, optionalPath).render
    assert(clearedHtml.contains("value=\"\""), clearedHtml)

  test("native bad input omits the controlled value binding"):
    val output = DateInput[String](
      DateInput.State(DateDraft.fromNative("", hasBadInput = true), shouldValidate = false),
      _.toString,
      elemId = "due-date"
    ).render

    assert(!output.contains("value="), output)

  test("standalone validation stays quiet while editing and announces translated errors"):
    I18n.install(
      Messages.of(
        Locale.PtBr,
        Catalog(
          Locale.PtBr,
          Map("Enter a valid date" -> CatalogEntry.Text("Informe uma data válida")),
          Map.empty
        )
      )
    )
    val draft = DateDraft.fromNative("", hasBadInput = true)
    val editing = DateInput[String](
      DateInput.State(draft, shouldValidate = false),
      _.toString,
      elemId = "due-date"
    ).render
    val validated = DateInput[String](
      DateInput.State(draft, shouldValidate = true),
      _.toString,
      elemId = "due-date"
    ).render

    assert(!editing.contains("aria-invalid=\"true\""), editing)
    assert(!editing.contains("Informe uma data válida"), editing)
    assert(validated.contains("aria-invalid=\"true\""), validated)
    assert(validated.contains("aria-describedby=\"due-date-error\""), validated)
    assert(validated.contains("role=\"alert\""), validated)
    assert(validated.contains("Informe uma data válida"), validated)

  test("standalone required and bounds errors use current configuration"):
    val date = LocalDate.of(2026, 5, 21)
    val requiredEmpty = DateInput[String](
      DateInput.State(DateDraft.empty, shouldValidate = true),
      _.toString,
      elemId = "required-date",
      required = true
    ).render
    val optionalEmpty = DateInput[String](
      DateInput.State(DateDraft.empty, shouldValidate = true),
      _.toString,
      elemId = "optional-date"
    ).render
    val state = DateInput.State(DateDraft.fromValue(Some(date)), shouldValidate = true)
    val rejected = DateInput[String](
      state,
      _.toString,
      elemId = "bounded-date",
      bounds = DateBounds(min = Some(date.plusDays(1)))
    ).render
    val accepted = DateInput[String](
      state,
      _.toString,
      elemId = "bounded-date",
      bounds = DateBounds(min = Some(date))
    ).render

    assert(requiredEmpty.contains("This field is required"), requiredEmpty)
    assert(!optionalEmpty.contains("aria-invalid=\"true\""), optionalEmpty)
    assert(rejected.contains("Enter a date on or after May 22, 2026"), rejected)
    assert(!accepted.contains("aria-invalid=\"true\""), accepted)

  test("invalid date editing stays quiet until validation and then blocks command submission"):
    val invalid = DateInput.Event.Edited(DateDraft.fromNative("", hasBadInput = true))
    val editing = SaveDates.form
      .setValue(_.requiredDate, LocalDate.of(2026, 5, 20))
      .setDateInput(_.optionalDate, invalid)

    assertEquals(editing.errorsOf(_.optionalDate), Nil)

    val (submitted, effect) = editing.submit
    assertEquals(effect, PageEffect.None)
    assertEquals(submitted.errorsOf(_.optionalDate).map(_.code.value), List("INVALID_DATE"))

  test("native invalid validation announces a translated accessible date error"):
    I18n.install(
      Messages.of(
        Locale.PtBr,
        Catalog(
          Locale.PtBr,
          Map("Enter a valid date" -> CatalogEntry.Text("Informe uma data válida")),
          Map.empty
        )
      )
    )
    val invalid = DateInput.Event.Validated(DateDraft.fromNative("", hasBadInput = true))
    val form = SaveDates.form
      .setValue(_.requiredDate, LocalDate.of(2026, 5, 20))
      .setDateInput(_.optionalDate, invalid)
    val control = FormUi.date[String, Dates](form, _.optionalDate, onInput = _.toString).render
    val errors = FormUi
      .fieldErrors[String, Dates, Option[LocalDate]](
        form,
        _.optionalDate
      )
      .render

    assert(control.contains("aria-invalid=\"true\""), control)
    assert(control.contains("aria-describedby=\"optionalDate-error\""), control)
    assert(errors.contains("role=\"alert\""), errors)
    assert(errors.contains("Informe uma data válida"), errors)

  test("configured bounds block a prefilled date before a command is emitted"):
    I18n.install(
      Messages.of(
        Locale.PtBr,
        Catalog(
          Locale.PtBr,
          Map(
            "Enter a date on or after {min}" -> CatalogEntry.Text(
              "Informe uma data igual ou posterior a {min}"
            )
          ),
          Map.empty
        )
      )
    )
    val form = SaveDates.form
      .withDateBounds(
        _.requiredDate,
        DateBounds(Some(LocalDate.of(2026, 1, 10)), Some(LocalDate.of(2026, 12, 20)))
      )
      .setValue(_.requiredDate, LocalDate.of(2026, 1, 5))
      .setValue(_.optionalDate, Option.empty[LocalDate])

    val (submitted, effect) = form.submit

    assertEquals(effect, PageEffect.None)
    assertEquals(
      submitted.errorsOf(_.requiredDate).map(_.code.value),
      List("DATE_BEFORE_MINIMUM")
    )
    val renderedErrors = FormUi
      .fieldErrors[String, Dates, LocalDate](
        submitted,
        _.requiredDate
      )
      .render
    assert(renderedErrors.contains("Informe uma data igual ou posterior a 10/01/2026"))

  test("corrected date input clears the error and emits the exact typed command"):
    val invalid = DateInput.Event.Validated(DateDraft.fromNative("", hasBadInput = true))
    val corrected =
      DateInput.Event.Edited(DateDraft.fromNative("2026-05-21", hasBadInput = false))
    val form = SaveDates.form
      .setValue(_.requiredDate, LocalDate.of(2026, 5, 20))
      .setDateInput(_.optionalDate, invalid)
      .setDateInput(_.optionalDate, corrected)
    val (_, effect) = form.submit

    effect match
      case PageEffect.Command(_, args: Dates, _) =>
        assertEquals(args, Dates(LocalDate.of(2026, 5, 20), Some(LocalDate.of(2026, 5, 21))))
      case other => fail(s"expected command, got $other")

  test("rejection restores a valid pending date without newer native bad-input evidence"):
    val date = LocalDate.of(2026, 5, 20)
    val bounds = DateBounds(min = Some(date), max = Some(date.plusDays(1)))
    val initial = SaveDates.form.clearOnConfirm
      .withDateBounds(_.requiredDate, bounds)
      .setValue(_.requiredDate, date)
      .setValue(_.optionalDate, Option.empty[LocalDate])
    val (submitted, effect) = initial.submit
    val reqId = effect match
      case PageEffect.Command(_, args: Dates, Some(id)) =>
        assertEquals(args, Dates(date, None))
        id
      case other => fail(s"expected initial command, got $other")
    val edited = submitted.setDateInput(
      _.requiredDate,
      DateInput.Event.Edited(DateDraft.fromNative("", hasBadInput = true))
    )
    val restored = edited.reject(
      reqId,
      List(
        OperationError.Form(
          "REJECTED",
          TestMessages.text("Rejected")
        )
      )
    )

    assertEquals(restored.valueOf(_.requiredDate), date.toString)
    val (retried, retryEffect) = restored.submit
    retryEffect match
      case PageEffect.Command(_, args: Dates, _) => assertEquals(args, Dates(date, None))
      case other => fail(s"expected restored date command, got $other; errors=${retried.errors}")
    val (outOfBounds, _) = restored.setValue(_.requiredDate, date.minusDays(1)).submit
    assertEquals(
      outOfBounds.errorsOf(_.requiredDate).map(_.code.value),
      List("DATE_BEFORE_MINIMUM")
    )

  test("failure restores a valid pending date without newer native bad-input evidence"):
    val date = LocalDate.of(2026, 5, 20)
    val initial = SaveDates.form.clearOnConfirm
      .setValue(_.requiredDate, date)
      .setValue(_.optionalDate, Option.empty[LocalDate])
    val (submitted, effect) = initial.submit
    val reqId = effect match
      case PageEffect.Command(_, args: Dates, Some(id)) =>
        assertEquals(args, Dates(date, None))
        id
      case other => fail(s"expected initial command, got $other")
    val edited = submitted.setDateInput(
      _.requiredDate,
      DateInput.Event.Edited(DateDraft.fromNative("", hasBadInput = true))
    )
    val restored = edited.fail(
      reqId,
      message = TestMessages.text("Offline")
    )

    assertEquals(restored.valueOf(_.requiredDate), date.toString)
    val (retried, retryEffect) = restored.submit
    retryEffect match
      case PageEffect.Command(_, args: Dates, _) => assertEquals(args, Dates(date, None))
      case other => fail(s"expected restored date command, got $other; errors=${retried.errors}")

  test("further native partial edits quiet feedback without losing invalid evidence"):
    val path: FormPath[Dates, LocalDate | Option[LocalDate]] = FormPath("optionalDate")
    val initial = SaveDates.form.setValue(_.requiredDate, LocalDate.of(2026, 6, 14))
    val validated = initial.setDateInput(
      path,
      syntheticNativeEvent(dateControl(initial, path), "blur", "", true)
    )
    assertEquals(validated.errorsOf(path).map(_.code.value), List("INVALID_DATE"))
    val editing = validated.setDateInput(
      path,
      syntheticNativeEvent(dateControl(validated, path), "keyup", "", true, "6")
    )
    assertEquals(editing.errorsOf(path), Nil)
    assertEquals(editing.submit._2, PageEffect.None)
    assertEquals(editing.submit._1.errorsOf(path).map(_.code.value), List("INVALID_DATE"))
    val current = DateInput.State(DateDraft.NativeBadInput, shouldValidate = true)
    val control = DateInput[DateInput.Event](current, identity, elemId = "partial")
    val event = syntheticNativeEvent(control, "keyup", "", true, "6")
    val standalone = current.updated(event)
    assertEquals(standalone.draft, DateDraft.NativeBadInput)
    assertEquals(standalone.shouldValidate, false)
    val html = DateInput[DateInput.Event](standalone, identity, elemId = "partial").render
    assert(!html.contains("aria-invalid=\"true\""), html)

  test("unchanged Date blur retains domain feedback while another field is missing"):
    val domainError = ValidationError.Field("optionalDate", ValidationCode.InvalidDate)
    given MarcelValidator[Dates] with
      def validate(value: Dates): List[ValidationError] =
        if value.optionalDate.contains(LocalDate.of(2026, 6, 15)) then List(domainError)
        else Nil
    val path: FormPath[Dates, LocalDate | Option[LocalDate]] = FormPath("optionalDate")
    val complete = SaveDates.form
      .setValue(_.requiredDate, LocalDate.of(2026, 6, 14))
      .setValue(_.optionalDate, Some(LocalDate.of(2026, 6, 15)))
    val rejected = complete.submit._1
    assertEquals(rejected.errorsOf(path), List(domainError))
    val missing = rejected.setDraft("requiredDate", "")
    val blurred = missing.setDateInput(
      path,
      syntheticNativeEvent(dateControl(missing, path), "blur", "2026-06-15", false)
    )
    assertEquals(blurred.errorsOf(path), List(domainError))
    val corrected = blurred.setDateInput(
      path,
      syntheticNativeEvent(dateControl(blurred, path), "input", "2026-06-16", false)
    )
    assertEquals(corrected.errorsOf(path), Nil)

  test("Date blur checks this field and clears obsolete bounds feedback"):
    val path: FormPath[Dates, LocalDate | Option[LocalDate]] = FormPath("optionalDate")
    val initial = SaveDates.form
      .setValue(_.optionalDate, Some(LocalDate.of(2026, 6, 15)))
      .withDateBounds(path, DateBounds(min = Some(LocalDate.of(2026, 6, 16))))
    val rejected = initial.setDateInput(
      path,
      syntheticNativeEvent(dateControl(initial, path), "blur", "2026-06-15", false)
    )
    assertEquals(rejected.errorsOf(path).map(_.code.value), List("DATE_BEFORE_MINIMUM"))
    val relaxed = rejected.withDateBounds(path, DateBounds())
    val blurred = relaxed.setDateInput(
      path,
      syntheticNativeEvent(dateControl(relaxed, path), "blur", "2026-06-15", false)
    )
    assertEquals(blurred.errorsOf(path), Nil)

  test("Date blur checks locally and full submit checks domain validation"):
    val domainError = ValidationError.Field("optionalDate", ValidationCode.InvalidDate)
    given MarcelValidator[Dates] with
      def validate(value: Dates): List[ValidationError] =
        if value.requiredDate.isAfter(value.optionalDate.getOrElse(value.requiredDate)) then
          List(domainError)
        else Nil
    val path: FormPath[Dates, LocalDate | Option[LocalDate]] = FormPath("optionalDate")
    val initial = SaveDates.form
      .setValue(_.requiredDate, LocalDate.of(2026, 6, 20))
      .setValue(_.optionalDate, Some(LocalDate.of(2026, 6, 15)))
    val rejected = initial.setDateInput(
      path,
      syntheticNativeEvent(dateControl(initial, path), "blur", "2026-06-15", false)
    )
    assertEquals(rejected.errorsOf(path), Nil)
    val submitted = rejected.submit
    assertEquals(submitted._2, PageEffect.None)
    assertEquals(submitted._1.errorsOf(path), List(domainError))
    val changed = submitted._1.setValue(_.requiredDate, LocalDate.of(2026, 6, 14))
    val accepted = changed.setDateInput(
      path,
      syntheticNativeEvent(dateControl(changed, path), "blur", "2026-06-15", false)
    )
    assertEquals(accepted.errorsOf(path), List(domainError))
    val acceptedSubmit = accepted.submit
    assertEquals(acceptedSubmit._1.errorsOf(path), Nil)
    acceptedSubmit._2 match
      case PageEffect.Command(_, args: Dates, _) =>
        assertEquals(args, Dates(LocalDate.of(2026, 6, 14), Some(LocalDate.of(2026, 6, 15))))
      case other => fail(s"expected a corrected complete command, got $other")

  test(
    "Date blur retains prior domain feedback until full submit replaces it"
  ):

    val dateError = ValidationError.Field("optionalDate", ValidationCode.InvalidDate)
    val otherError = ValidationError.Field(
      "requiredDate",
      ValidationCode.DateAfterMaximum,
      ValidationCode.DateAfterMaximum.args("max" -> LocalDate.of(2026, 6, 13))
    )
    given MarcelValidator[Dates] with
      def validate(value: Dates): List[ValidationError] =
        if value.requiredDate.isAfter(value.optionalDate.getOrElse(value.requiredDate)) then
          List(dateError)
        else List(otherError)

    val path: FormPath[Dates, LocalDate | Option[LocalDate]] = FormPath("optionalDate")
    val rejected = SaveDates.form
      .setValue(_.requiredDate, LocalDate.of(2026, 6, 20))
      .setValue(_.optionalDate, Some(LocalDate.of(2026, 6, 15)))
      .submit
      ._1
    assertEquals(rejected.errorsOf(path), List(dateError))
    val changed = rejected.setValue(_.requiredDate, LocalDate.of(2026, 6, 14))
    val blurred = changed.setDateInput(
      path,
      syntheticNativeEvent(dateControl(changed, path), "blur", "2026-06-15", false)
    )
    assertEquals(blurred.errorsOf(path), List(dateError))
    assertEquals(blurred.parse, Left(List(otherError)))
    val submitted = blurred.submit
    assertEquals(submitted._2, PageEffect.None)
    assertEquals(submitted._1.errorsOf(path), Nil)
    assertEquals(submitted._1.errorsOf("requiredDate"), List(otherError))

  test("Date blur, Enter and invalid handlers check only this field before submit"):
    val derived = FormSchema.fromProduct[Dates]
    val parseCalls = new AtomicInteger(0)
    val domainError = ValidationError.Field("optionalDate", ValidationCode.InvalidDate)
    val siblingError = ValidationError.Field("requiredDate", ValidationCode.InvalidDate)
    val formError = ValidationError.Form(ValidationCode.InvalidForm)
    given FormSchema[Dates] with
      def form: SchemaForm = derived.form
      def parse(values: Map[String, String], locale: Locale): Either[List[ValidationError], Dates] =
        val _ = parseCalls.incrementAndGet()
        Left(List(domainError))
    val path: FormPath[Dates, LocalDate | Option[LocalDate]] = FormPath("optionalDate")
    val initial = SaveDates.form
      .setValue(_.requiredDate, LocalDate.of(2026, 6, 14))
      .setValue(_.optionalDate, Some(LocalDate.of(2026, 6, 15)))
      .withErrors(List(siblingError, formError))
    val observed = List("blur", "keydown", "invalid").foldLeft(initial) { (current, eventName) =>
      current.setDateInput(
        path,
        syntheticNativeEvent(dateControl(current, path), eventName, "2026-06-15", false, "Enter")
      )
    }
    assertEquals(parseCalls.get(), 0)
    assertEquals(observed.errorsOf(path), Nil)
    assertEquals(observed.errorsOf("requiredDate"), List(siblingError))
    assertEquals(observed.formErrors, List(formError))
    val submitted = observed.submit
    assertEquals(submitted._2, PageEffect.None)
    assertEquals(submitted._1.errorsOf(path), List(domainError))
    assertEquals(submitted._1.errorsOf("requiredDate"), Nil)

  private val optional: FormPath[Dates, LocalDate | Option[LocalDate]] = FormPath("optionalDate")
  private val resetDay = LocalDate.of(2026, 6, 14)

  private def nativeInput(vnode: VNode): Option[VNode.Element] = vnode match
    case node: VNode.Element if node.sel == "input" => Some(node)
    case node: VNode.Element => node.children.iterator.flatMap(nativeInput).nextOption()
    case _ => None

  private def renderedResetControl(form: CommandFormHandle[?, Unit, Dates]): VNode.Element =
    nativeInput(
      Rendering.toVNode(
        FormUi.datePath[DateInput.Event, Dates](
          form,
          optional,
          elemId = "optional-date",
          onInput = identity
        ),
        (_: DateInput.Event) => (),
        _ => DateInput.Event.Ignored
      )
    ).getOrElse(fail("Expected native input"))

  private def renderedResetContainer(form: CommandFormHandle[?, Unit, Dates]): VNode.Element =
    Rendering.toVNode(
      dateControl(form, optional),
      (_: DateInput.Event) => (),
      _ => DateInput.Event.Ignored
    ) match
      case node: VNode.Element => node
      case _ => fail("Expected stable Date container")

  private def observedEvent(form: CommandFormHandle[?, Unit, Dates]): DateInput.Event =
    syntheticNativeEvent(dateControl(form, optional), "keyup", "", true, "1")

  test("reset replaces the rendered control even when the optional wire remains empty"):
    val initial = SaveDates.form.setValue(_.requiredDate, resetDay)
    val before = renderedResetControl(initial)
    val reset = initial.reset.setValue(_.requiredDate, resetDay)
    val after = renderedResetControl(reset)
    assertEquals(initial.parse, Right(Dates(resetDay, None)))
    assertEquals(reset.parse, Right(Dates(resetDay, None)))
    assertEquals(before.data.props.get("value"), Some[Any](""))
    assertEquals(before.data.props.get("value"), after.data.props.get("value"))
    assertEquals(renderedResetContainer(initial).data.key, renderedResetContainer(reset).data.key)
    assertEquals(before.sel, "input")
    assertEquals(after.sel, "input")
    assert(before.data.key != after.data.key, "Reset must replace the actual input VNode")

  test("native observation and another field keep the rendered control identity"):
    val initial = SaveDates.form.setValue(_.requiredDate, resetDay)
    val observed = initial.setDateInput(optional, observedEvent(initial))
    val unrelated = observed
      .setDraft("requiredDate", "2026-06-14")
      .withDateBounds(optional, DateBounds(min = Some(LocalDate.of(2026, 1, 1))))
      .withErrors(List(ValidationError.Field("requiredDate", ValidationCode.InvalidDate)))
    assertEquals(renderedResetControl(initial).data.key, renderedResetControl(observed).data.key)
    assertEquals(renderedResetControl(observed).data.key, renderedResetControl(unrelated).data.key)
    assertEquals(renderedResetControl(observed).data.props.get("value"), None)
    assertEquals(
      unrelated.parse.left.toOption.toList.flatten.map(_.code),
      List(ValidationCode.InvalidDate)
    )

  test("explicit same-value replacement changes the rendered identity for only that field"):
    val initial = SaveDates.form.setValue(_.requiredDate, resetDay)
    val replaced = initial.setValue(_.optionalDate, Option.empty[LocalDate])
    assertEquals(replaced.parse, Right(Dates(resetDay, None)))
    assert(
      renderedResetControl(initial).data.key != renderedResetControl(replaced).data.key,
      "Replacement must replace the actual input VNode"
    )
    val drafted = replaced.setDraft(optional, "")
    assertEquals(drafted.parse, Right(Dates(resetDay, None)))
    assert(
      renderedResetControl(replaced).data.key != renderedResetControl(drafted).data.key,
      "Explicit draft replacement must reach the input"
    )

  test("clear on dispatch and actual pending restoration replace the rendered control"):
    val initial = SaveDates.form.clearOnConfirm.setValue(_.requiredDate, resetDay)
    val (submitted, effect) = initial.submit
    val request = effect match
      case PageEffect.Command(_, _, Some(request)) => request
      case _ => fail("Expected command with request")
    assert(
      renderedResetControl(initial).data.key != renderedResetControl(submitted).data.key,
      "Dispatch clear must replace the actual input VNode"
    )
    val stale = submitted.fail(ClientReqId.fresh())
    assertEquals(renderedResetControl(submitted).data.key, renderedResetControl(stale).data.key)
    val ignoredConfirmation = submitted.confirm(ClientReqId.fresh())
    val ignoredRejection = submitted.reject(ClientReqId.fresh(), Nil)
    assertEquals(
      renderedResetControl(ignoredConfirmation).data.key,
      renderedResetControl(submitted).data.key
    )
    assertEquals(
      renderedResetControl(ignoredRejection).data.key,
      renderedResetControl(submitted).data.key
    )
    val rejected = submitted.reject(request, Nil)
    assertEquals(rejected.parse, Right(Dates(resetDay, None)))
    assert(
      renderedResetControl(submitted).data.key != renderedResetControl(rejected).data.key,
      "Rejection restoration must reach the input"
    )
    val confirmed = submitted.confirm(request)
    val resetAfter = submitted.resetAfter(request)
    assert(
      renderedResetControl(submitted).data.key != renderedResetControl(confirmed).data.key,
      "Confirmation reset must reach the input"
    )
    assert(
      renderedResetControl(submitted).data.key != renderedResetControl(resetAfter).data.key,
      "Requested reset must reach the input"
    )
    val restored = submitted.fail(request)
    assertEquals(restored.parse, Right(Dates(resetDay, None)))
    assert(
      renderedResetControl(submitted).data.key != renderedResetControl(restored).data.key,
      "Pending restoration must replace the actual input VNode"
    )

  test("a second reset remains an explicit replacement without an intermediate observation"):
    val initial = SaveDates.form.setValue(_.requiredDate, resetDay)
    val once = initial.reset.setValue(_.requiredDate, resetDay)
    val twice = once.reset.setValue(_.requiredDate, resetDay)
    assert(
      renderedResetControl(once).data.key != renderedResetControl(twice).data.key,
      "Each reset must reach the rendered control"
    )
    assert(
      renderedResetControl(initial).data.key != renderedResetControl(twice).data.key,
      "Coalesced resets must replace the original control"
    )
    assertEquals(twice.parse, Right(Dates(resetDay, None)))

  test("old rendered handlers still apply legitimate input to the current reset owner"):
    val initial = SaveDates.form.setValue(_.requiredDate, resetDay)
    val oldObservation = observedEvent(initial)
    val reset = initial.reset.setValue(_.requiredDate, resetDay)
    val current = reset.setDateInput(optional, oldObservation)
    assertEquals(
      current.parse.left.toOption.toList.flatten.map(_.code),
      List(ValidationCode.InvalidDate)
    )
    assertEquals(renderedResetControl(current).data.key, renderedResetControl(reset).data.key)

  test("standalone initialization and reset have distinct rendered identity"):
    def inputNode(state: DateInput.State): VNode.Element =
      val html = DateInput(state, identity[DateInput.Event], elemId = "standalone-date")
      nativeInput(Rendering.toVNode(html, (_: DateInput.Event) => (), _ => DateInput.Event.Ignored))
        .getOrElse(fail("Missing standalone input"))
    val initial = DateInput.State.empty
    assertEquals(inputNode(initial).data.key, inputNode(DateInput.State.empty).data.key)
    val reset = initial.reset()
    assert(inputNode(initial).data.key != inputNode(reset).data.key, "Reset must reach the input")
    assert(
      inputNode(reset).data.key != inputNode(reset.reset()).data.key,
      "Second reset must reach the input"
    )
    val dated = DateInput.State(DateDraft.fromValue(Some(resetDay)), shouldValidate = false)
    val datedReset = dated.reset(Some(resetDay))
    assertEquals(inputNode(dated).data.props.get("value"), Some[Any]("2026-06-14"))
    assertEquals(
      inputNode(dated).data.props.get("value"),
      inputNode(datedReset).data.props.get("value")
    )
    assert(
      inputNode(dated).data.key != inputNode(datedReset).data.key,
      "Same default reset must reach the input"
    )

  private val required: FormPath[Dates, LocalDate | Option[LocalDate]] = FormPath("requiredDate")

  private def nativeValue(html: Html[DateInput.Event]): Option[Any] =
    nativeInput(Rendering.toVNode(html, (_: DateInput.Event) => (), _ => DateInput.Event.Ignored))
      .getOrElse(fail("Expected native input"))
      .data
      .props
      .get("value")

  private def renderedErrors(
      form: CommandFormHandle[?, ?, Dates],
      path: FormPath[Dates, LocalDate | Option[LocalDate]]
  ): String =
    FormUi.fieldErrorsPath[DateInput.Event, Dates, LocalDate | Option[LocalDate]](form, path).render

  private def spacedDates(path: FormPath[Dates, LocalDate | Option[LocalDate]]): Dates =
    if path == optional then Dates(resetDay, Some(resetDay)) else Dates(resetDay, None)

  test("validation retains invalid dates the native control reports as empty"):
    I18n.install(
      Messages.of(
        Locale.PtBr,
        Catalog(
          Locale.PtBr,
          Map(
            "Enter a valid date" -> CatalogEntry.Text("Informe uma data válida"),
            "This field is required" -> CatalogEntry.Text("Este campo é obrigatório")
          ),
          Map.empty
        )
      )
    )
    for path <- List(required, optional) do
      val rejected = SaveDates.form.setValue(_.requiredDate, resetDay).setDraft(path, "2026-02-30")
      val html = dateControl(rejected, path)
      for event <- List(
          syntheticNativeEvent(html, "blur", "", false),
          syntheticNativeEvent(html, "keydown", "", false, "Enter")
        )
      do
        val checked = rejected.setDateInput(path, event)
        assertEquals(checked.valueOf(path), "2026-02-30")
        assertEquals(checked.errorsOf(path).map(_.code.value), List("INVALID_DATE"))
        assertEquals(checked.submit._2, PageEffect.None)
        assertEquals(
          checked.submit(None, TypedDb.detached[Nothing](Map.empty), ())._2,
          PageEffect.None
        )
        val rendered = dateControl(checked, path).render
        assert(rendered.contains("aria-invalid=\"true\""), rendered)
        assert(rendered.contains(s"aria-describedby=\"${path.name}-error\""), rendered)
        val errors = renderedErrors(checked, path)
        assert(errors.contains(s"id=\"${path.name}-error\""), errors)
        assert(errors.contains("Informe uma data válida"), errors)
        assert(!errors.contains("Este campo é obrigatório"), errors)
      val validated = rejected.setDateInput(path, syntheticNativeEvent(html, "blur", "", false))
      val cleared =
        validated.setDateInput(path, syntheticNativeEvent(html, "keyup", "", false, "Backspace"))
      assertEquals(cleared.valueOf(path), "")
      assertEquals(cleared.errorsOf(path), Nil)
      val recheckedEmpty = cleared.setDateInput(
        path,
        syntheticNativeEvent(dateControl(cleared, path), "blur", "", false)
      )
      assertEquals(recheckedEmpty.valueOf(path), "")
      assertEquals(
        recheckedEmpty.errorsOf(path).map(_.code.value),
        if path == required then List("REQUIRED_FIELD_MISSING") else Nil
      )
      for current <- List(validated.reset, validated.setDraft(path, "")) do
        val checked = current.setDateInput(path, DateInput.Event.Validated(DateDraft.empty))
        val isRequired = path == required
        assertEquals(checked.valueOf(path), "")
        assertEquals(
          checked.errorsOf(path).map(_.code.value),
          if isRequired then List("REQUIRED_FIELD_MISSING") else Nil
        )
        assertEquals(nativeValue(dateControl(checked, path)), Some[Any](""))
        val control = dateControl(checked, path).render
        val errors = renderedErrors(checked, path)
        assertEquals(control.contains("aria-invalid=\"true\""), isRequired, control)
        assertEquals(
          control.contains(s"aria-describedby=\"${path.name}-error\""),
          isRequired,
          control
        )
        assertEquals(errors.contains("Este campo é obrigatório"), isRequired, errors)
        assert(!errors.contains("Informe uma data válida"), errors)
    val standalone = DateInput.State(DateDraft.Raw("2026-02-30"), shouldValidate = false)
    val html = DateInput(standalone, identity[DateInput.Event], "standalone")
    for event <- List(
        syntheticNativeEvent(html, "blur", "", false),
        syntheticNativeEvent(html, "keydown", "", false, "Enter")
      )
    do
      val checked = standalone.updated(event)
      assertEquals(checked.draft, standalone.draft)
      assertEquals(checked.shouldValidate, true)
    val validated = standalone.updated(syntheticNativeEvent(html, "blur", "", false))
    for isRequired <- List(true, false) do
      val translated =
        DateInput(validated, identity[DateInput.Event], "standalone", required = isRequired).render
      assert(translated.contains("aria-invalid=\"true\""), translated)
      assert(translated.contains("aria-describedby=\"standalone-error\""), translated)
      assert(translated.contains("role=\"alert\""), translated)
      assert(translated.contains("Informe uma data válida"), translated)
      assert(!translated.contains("Este campo é obrigatório"), translated)
    assertEquals(
      validated.updated(syntheticNativeEvent(html, "keyup", "", false, "Backspace")).draft,
      DateDraft.empty
    )
    val resetChecked = validated.reset().updated(syntheticNativeEvent(html, "blur", "", false))
    assertEquals(resetChecked.draft, DateDraft.empty)
    assertEquals(resetChecked.shouldValidate, true)
    for isRequired <- List(true, false) do
      val resetHtml =
        DateInput(resetChecked, identity[DateInput.Event], "standalone", required = isRequired)
      assertEquals(nativeValue(resetHtml), Some[Any](""))
      val rendered = resetHtml.render
      assertEquals(rendered.contains("aria-invalid=\"true\""), isRequired, rendered)
      assertEquals(rendered.contains("aria-describedby=\"standalone-error\""), isRequired, rendered)
      assertEquals(rendered.contains("Este campo é obrigatório"), isRequired, rendered)
      assert(!rendered.contains("Informe uma data válida"), rendered)
    I18n.install(Messages.source)

  test("accepted raw dates bind the canonical native wire independently of bounds"):
    for path <- List(required, optional) do
      val form = SaveDates.form.setValue(_.requiredDate, resetDay).setDraft(path, " 2026-06-14 ")
      assertEquals(form.valueOf(path), " 2026-06-14 ")
      assertEquals(nativeValue(dateControl(form, path)), Some[Any]("2026-06-14"))
      for effect <- List(
          form.submit._2,
          form.submit(None, TypedDb.detached[Nothing](Map.empty), ())._2
        )
      do
        effect match
          case PageEffect.Command(_, args: Dates, _) => assertEquals(args, spacedDates(path))
          case other => fail(s"Expected canonical date command, got $other")
      val bounded = form.withDateBounds(path, DateBounds(min = Some(resetDay.plusDays(1))))
      assertEquals(nativeValue(dateControl(bounded, path)), Some[Any]("2026-06-14"))
      for (submitted, effect) <- List(
          bounded.submit,
          bounded.submit(None, TypedDb.detached[Nothing](Map.empty), ())
        )
      do
        assertEquals(effect, PageEffect.None)
        assertEquals(submitted.errorsOf(path).map(_.code.value), List("DATE_BEFORE_MINIMUM"))
      val blurred = bounded.setDateInput(
        path,
        syntheticNativeEvent(dateControl(bounded, path), "blur", "2026-06-14", false)
      )
      assertEquals(blurred.valueOf(path), " 2026-06-14 ")
      assertEquals(blurred.errorsOf(path).map(_.code.value), List("DATE_BEFORE_MINIMUM"))
    val standalone = DateInput.State(DateDraft.Raw(" 2026-06-14 "), shouldValidate = false)
    assertEquals(
      nativeValue(DateInput(standalone, identity[DateInput.Event], "standalone")),
      Some[Any]("2026-06-14")
    )

  test("validation of the same parsed date retains real server rejection feedback"):
    for path <- List(required, optional) do
      val form = SaveDates.form.setValue(_.requiredDate, resetDay).setDraft(path, " 2026-06-14 ")
      val (pending, effect) = form.submit
      val request = effect match
        case PageEffect.Command(_, args: Dates, Some(id)) =>
          assertEquals(args, spacedDates(path))
          id
        case other => fail(s"Expected actual submitted command, got $other")
      val rejected = pending.reject(
        request,
        List(
          OperationError.Field(
            path.name,
            "SERVER_DATE_REJECTED",
            TestMessages.text("Rejected date")
          )
        )
      )
      assertEquals(rejected.valueOf(path), " 2026-06-14 ")
      assertEquals(rejected.errorsOf(path).map(_.code.value), List("SERVER_DATE_REJECTED"))
      val html = dateControl(rejected, path)
      for event <- List(
          syntheticNativeEvent(html, "blur", "2026-06-14", false),
          syntheticNativeEvent(html, "keydown", "2026-06-14", false, "Enter")
        )
      do
        val validated = rejected.setDateInput(path, event)
        assertEquals(validated.valueOf(path), " 2026-06-14 ")
        assertEquals(validated.errorsOf(path), rejected.errorsOf(path))
        for retained <- List(
            validated.submit._2,
            validated.submit(None, TypedDb.detached[Nothing](Map.empty), ())._2
          )
        do
          retained match
            case PageEffect.Command(_, args: Dates, _) => assertEquals(args, spacedDates(path))
            case other => fail(s"Expected retained date command, got $other")
    val standalone = DateInput.State(DateDraft.Raw(" 2026-06-14 "), shouldValidate = true)
    val html = DateInput(standalone, identity[DateInput.Event], "standalone")
    val checked = standalone.updated(syntheticNativeEvent(html, "blur", "2026-06-14", false))
    assertEquals(checked.draft, standalone.draft)
    assertEquals(checked.shouldValidate, true)
