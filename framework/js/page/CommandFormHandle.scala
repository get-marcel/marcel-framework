package marcel.page

import cats.data.NonEmptyList
import marcel.core.*
import marcel.entity.*
import marcel.forms.*
import marcel.native.*
import marcel.read.*
import marcel.schema.*
import marcel.transport.SeenArgument
import marcel.values.*
import marcel.ui.FileInput
import io.circe.Json
import scala.annotation.publicInBinary
import java.time.{Instant, LocalDate, LocalTime, YearMonth}
import marcel.i18n.{FrameworkCopy, I18n, Message}
import marcel.ui.{
  ColorInput,
  DateInput,
  DateIntervalInput,
  DateTimeInput,
  DateTimeIntervalInput,
  FormUi,
  MonthIntervalInput,
  TimeOfDayIntervalInput,
  Input,
  NumberInput,
  MonthInput,
  WeekInput,
  Select,
  SelectChoice,
  SelectError,
  SelectOption,
  SliderError,
  SliderObservation,
  SliderRangeEvaluator,
  SliderRules,
  SliderSelection,
  TimeInput
}

private[marcel] final case class SliderRegistration(
    rules: SliderRules,
    evaluator: SliderRangeEvaluator
)

final case class CommandFormHandle[S, AuthContext, A](
    spec: CommandSpec[S, AuthContext, A, Any],
    handle: FormHandle[A],
    lastReqId: Option[ClientReqId] = None,
    resetOnConfirm: Boolean = false,
    pendingEdits: Option[Map[String, String]] = None,
    confirmed: Boolean = false,
    private[marcel] val sliderRegistrations: Map[String, SliderRegistration] = Map.empty,
    private[marcel] val fileInputs: Map[String, FileInput.State] = Map.empty,
    private[marcel] val colorInputOwner: Option[ColorInput.Owner],
    private[marcel] val colorEditors: Map[String, ColorInput.Editor] = Map.empty,
    private[marcel] val submission: Option[CommandFormHandle.Submission[A]] = None,
    private[marcel] val editConflict: Option[EditConflict] = None,
    private[marcel] val fieldRefusal: Option[FieldRefusal] = None
):
  /** Makes the `Patch` argument `field` edit the row `ref`. Naming another row than before resets
    * the form. Read the form through [[bind]].
    */
  inline def editing[Shape](
      inline field: A => Patch[Shape],
      ref: RefTo[PatchShape.EntityOf[Shape]]
  ): CommandFormHandle[S, AuthContext, A] =
    editingRow(FormPath.field(field).name, ref.toRef)

  @publicInBinary private[marcel] def editingRow(
      argument: String,
      ref: Ref
  ): CommandFormHandle[S, AuthContext, A] =
    if handle.editedRows.get(argument).exists(_.ref == ref) then this
    else
      val current = if handle.editedRows.contains(argument) then reset else this
      current.copy(handle =
        current.handle.copy(editedRows =
          current.handle.editedRows.updated(argument, EditedRow(ref))
        )
      )

  /** The form over its edited rows as they stand in `db`: `Pending` while a row has not reached
    * this client, `Absent` once one is gone. A field without an edit shows its row's current value,
    * so a change saved elsewhere appears; an edited field keeps the person's text. Bind on every
    * view and before every update that observes the form; `submit` with a `db` binds itself. Throws
    * `IllegalStateException` when a `Patch` argument was not given a row with [[editing]].
    *
    * {{{
    * m.edit.bind(db) match
    *   case SliceOne.Found(form) => FormUi.inputPath(form, title, onInput = Msg.Title(_))
    *   case SliceOne.Pending => Spinner()
    *   case SliceOne.Absent => p(t(Copy.taskGone))
    * }}}
    */
  def bind(db: TypedDb[S])(using
      formSchema: FormSchema[A]
  ): SliceOne[CommandFormHandle[S, AuthContext, A]] =
    val rows = formSchema.patchArgs.map { patchArg =>
      val row = handle.editedRows.getOrElse(patchArg.argument, PatchArg.unbound(patchArg.argument))
      patchArg.argument -> patchArg.bind(db, row.ref, handle.locale)
    }
    val lookups = rows.map(_._2)
    if lookups.contains(SliceOne.Absent) then SliceOne.Absent
    else if lookups.contains(SliceOne.Pending) then SliceOne.Pending
    else
      val bound = rows.collect { case (argument, SliceOne.Found(row)) => argument -> row }
      SliceOne.Found(copy(handle = bound.foldLeft(handle) { case (current, (argument, row)) =>
        current.withBoundRow(argument, row, I18n.current)
      }))

  /** What the last save met when it was refused because someone else changed the same data: the
    * fields still to settle, with the value seen and the current one. `None` once the person
    * settles them, by typing, with [[useCurrent]] or by saving again. [[formErrors]] already holds
    * the message, and the errors of each field its current value.
    */
  def conflict: Option[Conflict[A]] =
    openConflict.flatMap(_.facts).map { facts =>
      val open = facts.changes.filter(change => handle.isInEditConflict(change.field))
      // A `Patch` field rests on its row, which can change again.
      Conflict(
        facts.copy(changes =
          open.map(change =>
            change.copy(current = handle.newerValue(change.field).getOrElse(change.current))
          )
        )
      )
    }

  /** The message the command answered with, while [[conflict]] is open, for a page that does not
    * draw [[formErrors]], which hold it too. Reading it while the page is drawn counts as showing
    * it, so the shell gives no other notice of it: read it only to draw it.
    */
  def conflictMessage: Option[Message] =
    openEditConflict.foreach(ShownConflicts.show)
    openConflict.map(_.message)

  /** Replace the person's text in a field of [[conflict]] with the current value, as a "use the
    * current value" button does. A field that is not in conflict stays as it is.
    */
  def useCurrent[B](field: FormPath[A, B])(using
      formSchema: FormSchema[A]
  ): CommandFormHandle[S, AuthContext, A] =
    val settled = for
      _ <- Option.unless(isAwaitingVerification || submitting)(())
      refusal <- openConflict.flatMap(_.facts)
      change <- refusal.changes.find(_.field == field.name)
      if handle.isInEditConflict(change.field)
      definition <- formSchema.form.field(change.field)
    yield
      if formSchema.patchFields.contains(change.field) then
        copy(handle = handle.withoutEdit(definition))
      else holdingStored(definition, change.current, refusal.compared.at)
    settled.fold(this)(_.synchronizeFileInput(field.name))

  inline def useCurrent[B](inline selector: A => B)(using
      FormSchema[A]
  ): CommandFormHandle[S, AuthContext, A] =
    useCurrent(FormPath.select(selector))

  private def holdingStored(
      definition: SchemaFormField,
      value: Json,
      position: EventId
  ): CommandFormHandle[S, AuthContext, A] =
    val held = handle.holdStored(definition, value)
    copy(handle = held.copy(seen = held.seen.restingAt(position, List(definition.name))))

  private def settledField(field: String)(using
      FormSchema[A]
  ): CommandFormHandle[S, AuthContext, A] =
    if handle.isEditForm then copy(handle = handle.settled(DraftKey.parse(field).field))
    else this

  private[marcel] def colorInputState(field: String)(using FormSchema[A]): ColorInput.State =
    ColorInput.fromForm(
      handle.textDraftOf(field),
      colorInputOwner.getOrElse(
        throw IllegalArgumentException(s"Color input field $field requires a HexColor schema")
      ),
      field,
      handle.inputRevisions.current(field),
      colorEditors.get(field)
    )

  private def colorFailures: List[ValidationError.Field] =
    colorEditors.toList.sortBy(_._1).flatMap { (field, editor) =>
      ColorInput.pendingError(editor, handle.inputRevisions.current(field), field)
    }

  /** Apply a selection to this current owner and forward its focus effect from the page update.
    * Opening, candidate edits and cancellation preserve the accepted draft and existing feedback.
    */
  def updateColorInput(
      field: FormPath[A, HexColor | Option[HexColor]],
      event: ColorInput.Event
  )(using
      FormSchema[A]
  ): (CommandFormHandle[S, AuthContext, A], PageEffect[Nothing, S, AuthContext]) =
    val current = colorInputState(field.name)
    if submitting || isAwaitingVerification || !current.accepts(event) then (this, PageEffect.None)
    else
      val (next, focus) = current.updated(event)
      if next eq current then (this, PageEffect.None)
      else
        val observed = copy(colorEditors = colorEditors.updated(field.name, next.editor))
        val updated =
          if next.committed == current.committed then observed
          else
            observed.copy(
              handle = handle.setNativeDraft(DraftKey.Whole(field.name), next.raw, false),
              confirmed = false
            )
        (updated, PageEffect.Run(focus))

  inline def updateColorInput(
      inline selector: A => HexColor | Option[HexColor],
      event: ColorInput.Event
  )(using
      FormSchema[A]
  ): (CommandFormHandle[S, AuthContext, A], PageEffect[Nothing, S, AuthContext]) =
    updateColorInput(FormPath.select(selector), event)

  /** Registers a single-file field without replacing its current owner, feedback or initial values.
    */
  def withFileInput(field: FormPath[A, FileContent | Option[FileContent]])(using
      schema: FormSchema[A]
  ): CommandFormHandle[S, AuthContext, A] =
    if isAwaitingVerification then return this
    require(
      schema.form.field(field.name).exists(_.fieldDef.isInstanceOf[FieldDef.Json]),
      s"File input field ${field.name} requires FileContent JSON"
    )
    if fileInputs.contains(field.name) then this
    else
      copy(fileInputs =
        fileInputs.updated(
          field.name,
          FileInput.State
            .fromDraft(handle.valueOf(field), handle.inputRevisions.current(field.name))
        )
      )

  inline def withFileInput(inline selector: A => FileContent | Option[FileContent])(using
      FormSchema[A]
  ): CommandFormHandle[S, AuthContext, A] =
    withFileInput(FormPath.select(selector))

  private def synchronizeFileInput(field: String): CommandFormHandle[S, AuthContext, A] =
    if !fileInputs.contains(field) then this
    else
      val revision = handle.inputRevisions.current(field)
      copy(fileInputs =
        fileInputs.updated(field, FileInput.State.fromDraft(handle.valueOf(field), revision))
      )

  private[marcel] def fileInputState(field: String): FileInput.State =
    fileInputs.getOrElse(field, throw IllegalArgumentException(s"Unregistered file input: $field"))

  /** Applies a native event to this current form; clear, replacements and rollback share its owner.
    */
  def updateFileInput(
      field: FormPath[A, FileContent | Option[FileContent]],
      event: FileInput.Event
  )(using schema: FormSchema[A]): CommandFormHandle[S, AuthContext, A] =
    if event == FileInput.Event.Clear then chooseDraft(field.name, "")
    else updateObservedFileInput(field, event)

  inline def updateFileInput(
      inline selector: A => FileContent | Option[FileContent],
      event: FileInput.Event
  )(using FormSchema[A]): CommandFormHandle[S, AuthContext, A] =
    updateFileInput(FormPath.select(selector), event)

  private def updateObservedFileInput(
      field: FormPath[A, FileContent | Option[FileContent]],
      event: FileInput.Event
  )(using schema: FormSchema[A]): CommandFormHandle[S, AuthContext, A] =
    if isAwaitingVerification then return this
    val current = fileInputState(field.name)
    val next = if event == FileInput.Event.Validate then current else current.updated(event)
    if next eq current then
      if event == FileInput.Event.Validate then validateFileField(field.name) else this
    else
      val raw = next
        .result(false)
        .toOption
        .flatten
        .fold("")(FileContent.jsonText)
      val observed = copy(
        fileInputs = fileInputs.updated(field.name, next),
        handle = handle.setNativeDraft(DraftKey.Whole(field.name), raw, false),
        confirmed = false
      )
      if next.shouldValidate then observed.validateFileField(field.name) else observed

  private def fileFailures(using schema: FormSchema[A]): List[ValidationError.Field] =
    fileInputs.keys.toList.sorted.flatMap { field =>
      val required = schema.form
        .field(field)
        .getOrElse(throw IllegalArgumentException(s"Unknown file field: $field"))
        .required
      fileInputState(field).result(required).left.toOption.map(_.atField(field))
    }

  private def impliedFileErrors(
      failures: List[ValidationError.Field]
  )(using schema: FormSchema[A]): Set[ValidationError] =
    failures
      .filter(error => fileInputState(error.field).result(false).isLeft)
      .flatMap(error =>
        schema.form
          .coerceField(error.field, handle.valueOf(error.field), handle.locale)
          .left
          .toOption
          .toList
          .flatten
      )
      .toSet

  private def validateFileField(field: String)(using
      schema: FormSchema[A]
  ): CommandFormHandle[S, AuthContext, A] =
    val failures = fileFailures.collect { case error @ ValidationError.Field(`field`, _, _) =>
      error
    }
    val implied = impliedFileErrors(failures)
    val schemaErrors = schema.form
      .coerceField(field, handle.valueOf(field), handle.locale)
      .left
      .toOption
      .getOrElse(Nil)
      .filterNot(implied.contains)
    copy(
      fileInputs = fileInputs.updated(field, fileInputState(field).validate),
      handle = handle.validateField(field, schemaErrors)
    )

  def clearOnConfirm: CommandFormHandle[S, AuthContext, A] = copy(resetOnConfirm = true)

  def edits: Map[String, String] =
    handle.edits

  /** The errors of every field. Reading them while the page is drawn counts as showing them all, so
    * the shell gives no other notice of a refusal: read them here only to draw them.
    */
  def errors: Map[String, List[ValidationError]] =
    fieldRefusal.foreach(refusal => FieldRefusals.show(refusal, refusal.fields))
    visibleErrors

  private def visibleErrors: Map[String, List[ValidationError]] =
    val registeredFields =
      sliderRegistrations.keySet ++ fileInputs.keySet ++ colorEditors.keySet ++
        handle.editConflicts.keySet
    handle.errors.filterNot((field, _) => registeredFields.contains(field)) ++
      registeredFields.iterator
        .map(field => field -> visibleErrorsOf(field))
        .filter(_._2.nonEmpty)
        .toMap

  /** The errors of no single field, such as the message of an open [[conflict]]. Reading them does
    * not count as showing that message: the shell still gives its notice, unless the page draws
    * `FormUi.formErrors` or [[conflictMessage]].
    */
  def formErrors: List[ValidationError] =
    val feedback = submission
      .flatMap(_.recovery)
      .map(phase =>
        ValidationError
          .Form(ValidationCode.fromServer(FrameworkErrors.CommandHttpError), phase.message)
      )
    val conflict = openConflict.map(open =>
      ValidationError.Form(ValidationCode.fromServer(FrameworkErrors.EditConflict), open.message)
    )
    feedback.toList ++ conflict ++
      handle.formErrors.filterNot(EditConflictMessage.isEditConflict)

  private[marcel] def isAwaitingVerification: Boolean =
    submission.exists(_.recovery.isDefined)

  private[marcel] def isFieldLocked(shouldDisableWhenSubmitting: Boolean = true): Boolean =
    isAwaitingVerification || (shouldDisableWhenSubmitting && submitting)

  def submitting: Boolean =
    handle.submitting

  def valueOf(field: String): String =
    handle.valueOf(field)

  def valueOf[B](field: FormPath[A, B])(using SingleDraft[B]): String =
    handle.valueOf(field)

  inline def valueOf[B](inline selector: A => B)(using SingleDraft[B]): String =
    handle.valueOf(selector)

  /** The errors of `field`. Reading them while the page is drawn counts as showing them, as for
    * [[errors]].
    */
  def errorsOf(field: String): List[ValidationError] =
    fieldRefusal.foreach(FieldRefusals.show(_, Set(field)))
    visibleErrorsOf(field)

  private def visibleErrorsOf(field: String): List[ValidationError] =
    val files = fileInputs
      .get(field)
      .toList
      .filter(_.shouldValidate)
      .flatMap(
        _.result(false).left.toOption.map(_.atField(field))
      )
    val colors = colorFailures.filter(_.field == field)
    val otherErrors = files ++ registeredErrorsOf(field)
    val visible =
      if colors.isEmpty then otherErrors
      else otherErrors.filterNot(_.code == ValidationCode.RequiredFieldMissing)
    (colors ++ visible).distinct

  private def registeredErrorsOf(field: String): List[ValidationError] =
    selectionOf(field) match
      case None => handle.errorsOf(field)
      case Some(selection) =>
        val local = selection.result.left.toOption.map(_.atField(field)).toList
        if local.nonEmpty then local else handle.errorsOf(field)

  def errorsOf[B](field: FormPath[A, B]): List[ValidationError] =
    errorsOf(field.name)

  private[marcel] def feedbackOf(field: FormPath[A, ?]): FieldFeedback =
    val (silent, spoken) = errorsOf(field.name).partition(isSpokenElsewhere(field.name, _))
    FieldFeedback(spoken, silent)

  private def isSpokenElsewhere(field: String, error: ValidationError): Boolean =
    val refusals = handle.markedRefusals.filter(_.errors.contains(error))
    refusals.nonEmpty && refusals.forall(refusal =>
      refusal
        .speaker(marked => visibleErrorsOf(marked).contains(refusal.errorAt(marked)))
        .exists(_ != field)
    )

  inline def errorsOf[B](inline selector: A => B): List[ValidationError] =
    errorsOf(FormPath.select(selector))

  /** Observe native editing; unchanged stored text retains feedback and confirmation. An empty
    * observation records an explicit draft even when the field previously had no draft. A
    * validation observation checks this field's stored text and changes only its feedback: the
    * field's own errors win, then retained record or server feedback, then the browser's reason
    * when it judged the stored text, including the browser's normalized display of it. That reason
    * clears once the same editor stops rejecting the unchanged text, as when its rule is removed or
    * disabled. The browser enforces constraint attributes at native submit. Programmatic `submit`
    * uses the schema. Validation applies only to the current editor and draft. Use `setDraft` for
    * programmatic replacement.
    */
  def setInput(
      field: String,
      observation: Input.Observation
  )(using FormSchema[A]): CommandFormHandle[S, AuthContext, A] =
    if isAwaitingVerification then return this
    observation.intent match
      case Input.Observation.Intent.Validate(rejection, revision, raw, rendered, isDisplayed) =>
        val draft = handle.textDraftOf(field)
        if handle.inputRevisions.current(field) != revision then this
        else if draft == raw || (isDisplayed && draft == rendered) then
          copy(handle = handle.validateNative(field, rejection))
        else if draft == rendered then copy(handle = handle.validateField(field))
        else this
      case Input.Observation.Intent.Accepted(revision, draft) =>
        if handle.inputRevisions.current(field) != revision || handle.textDraftOf(field) != draft
        then this
        else copy(handle = handle.retireNativeError(field))
      case Input.Observation.Intent.Blurred => settledField(field)
      case Input.Observation.Intent.Edit(raw) =>
        if handle.drafts.get(field).contains(raw) then this
        else if fileInputs.contains(field) then chooseDraft(field, raw)
        else
          copy(
            handle = handle.setNativeDraft(DraftKey.parse(field), raw, false),
            confirmed = false
          )

  def setInput[B](
      field: FormPath[A, B],
      observation: Input.Observation
  )(using FormSchema[A], SingleDraft[B]): CommandFormHandle[S, AuthContext, A] =
    setInput(field.name, observation)

  inline def setInput[B](
      inline selector: A => B,
      observation: Input.Observation
  )(using FormSchema[A], SingleDraft[B]): CommandFormHandle[S, AuthContext, A] =
    setInput(FormPath.select(selector), observation)

  /** Apply an observation from `FormUi.duration`, as `setInput` does for a text input. */
  def setDurationInput(
      field: FormPath[A, FormUi.DurationValue],
      observation: Input.Observation
  )(using FormSchema[A]): CommandFormHandle[S, AuthContext, A] =
    setInput(field.name, observation)

  inline def setDurationInput(
      inline selector: A => FormUi.DurationValue,
      observation: Input.Observation
  )(using FormSchema[A]): CommandFormHandle[S, AuthContext, A] =
    setDurationInput(FormPath.select(selector), observation)

  def setDraft(field: String, raw: String): CommandFormHandle[S, AuthContext, A] =
    if isAwaitingVerification then return this
    val next = copy(
      handle = handle.setDraft(field, raw),
      confirmed = false
    )

    next.synchronizeFileInput(field)

  private def chooseDraft(field: String, raw: String): CommandFormHandle[S, AuthContext, A] =
    chosenIn(field, setDraft(field, raw))

  // Only a value the page fills counts as shown.
  private def chosenIn(
      field: String,
      next: CommandFormHandle[S, AuthContext, A]
  ): CommandFormHandle[S, AuthContext, A] =
    next.copy(handle = next.handle.copy(seen = handle.seen.chosen(field)))

  def setDraft[B](field: FormPath[A, B], raw: String)(using
      SingleDraft[B]
  ): CommandFormHandle[S, AuthContext, A] =
    setDraft(field.name, raw)

  inline def setDraft[B](
      inline selector: A => B,
      raw: String
  )(using SingleDraft[B]): CommandFormHandle[S, AuthContext, A] =
    setDraft(FormPath.select(selector), raw)

  /** `Edited` keeps provisional input quiet. `Validated` checks this date's required, date and
    * bounds rules; a passing check retains earlier submit or server errors until this date changes
    * or the next submit. Validation preserves equivalent values and invalid state observed as
    * empty.
    */
  def setDateInput(
      field: FormPath[A, LocalDate | Option[LocalDate]],
      event: DateInput.Event
  )(using formSchema: FormSchema[A]): CommandFormHandle[S, AuthContext, A] =
    observeDate(DraftKey.Whole(field.name), event)

  inline def setDateInput(
      inline selector: A => LocalDate | Option[LocalDate],
      event: DateInput.Event
  )(using FormSchema[A]): CommandFormHandle[S, AuthContext, A] =
    setDateInput(FormPath.select(selector), event)

  /** `Edited` keeps provisional input quiet. `Validated` checks this field's required and date-time
    * rules; a passing check retains earlier submit or server errors until this field's draft
    * changes or the next submit. Validation preserves equivalent instants and invalid state
    * observed as empty.
    */
  def setDateTimeInput(
      field: FormPath[A, Instant | Option[Instant]],
      event: DateTimeInput.Event
  )(using formSchema: FormSchema[A]): CommandFormHandle[S, AuthContext, A] =
    observeDateTime(DraftKey.Whole(field.name), event)

  inline def setDateTimeInput(
      inline selector: A => Instant | Option[Instant],
      event: DateTimeInput.Event
  )(using FormSchema[A]): CommandFormHandle[S, AuthContext, A] =
    setDateTimeInput(FormPath.select(selector), event)

  /** Configure inclusive limits that are rechecked before the command is emitted. */
  def withDateBounds(
      field: FormPath[A, LocalDate | Option[LocalDate]],
      bounds: DateBounds
  ): CommandFormHandle[S, AuthContext, A] =
    if isAwaitingVerification then return this
    copy(handle = handle.withDateBounds(field, bounds))

  inline def withDateBounds(
      inline selector: A => LocalDate | Option[LocalDate],
      bounds: DateBounds
  ): CommandFormHandle[S, AuthContext, A] =
    withDateBounds(FormPath.select(selector), bounds)

  /** `Edited` keeps provisional input quiet. `Validated` checks this month's required, month,
    * bounds and schema field rules. Unchanged checks retain prior record or server feedback until
    * this month changes or the next submit. Validation preserves equivalent values and invalid
    * state observed as empty.
    */
  def setMonthInput(
      field: FormPath[A, YearMonth | Option[YearMonth]],
      event: MonthInput.Event
  )(using formSchema: FormSchema[A]): CommandFormHandle[S, AuthContext, A] =
    observeMonth(DraftKey.Whole(field.name), event)

  inline def setMonthInput(
      inline selector: A => YearMonth | Option[YearMonth],
      event: MonthInput.Event
  )(using FormSchema[A]): CommandFormHandle[S, AuthContext, A] =
    setMonthInput(FormPath.select(selector), event)

  /** Apply native editing to the current form; validation retains unchanged external feedback.
    * Validation preserves equivalent values and invalid state observed as empty. Editing and reset
    * can replace them.
    */
  def setWeekInput(
      field: FormPath[A, YearWeek | Option[YearWeek]],
      event: WeekInput.Event
  )(using formSchema: FormSchema[A]): CommandFormHandle[S, AuthContext, A] =
    observeWeek(DraftKey.Whole(field.name), event)

  inline def setWeekInput(
      inline selector: A => YearWeek | Option[YearWeek],
      event: WeekInput.Event
  )(using FormSchema[A]): CommandFormHandle[S, AuthContext, A] =
    setWeekInput(FormPath.select(selector), event)

  /** Configure inclusive limits that are rechecked before the command is emitted. */
  def withMonthBounds(
      field: FormPath[A, YearMonth | Option[YearMonth]],
      bounds: MonthBounds
  ): CommandFormHandle[S, AuthContext, A] =
    if isAwaitingVerification then return this
    copy(handle = handle.withMonthBounds(field, bounds))

  inline def withMonthBounds(
      inline selector: A => YearMonth | Option[YearMonth],
      bounds: MonthBounds
  ): CommandFormHandle[S, AuthContext, A] =
    withMonthBounds(FormPath.select(selector), bounds)

  /** Store a native time change and validate only this field on request. */
  def setTimeInput(
      field: FormPath[A, LocalTime | Option[LocalTime]],
      event: TimeInput.Event
  )(using formSchema: FormSchema[A]): CommandFormHandle[S, AuthContext, A] =
    observeTime(DraftKey.Whole(field.name), event)

  private def observeTime(key: DraftKey, event: TimeInput.Event)(using
      FormSchema[A]
  ): CommandFormHandle[S, AuthContext, A] =
    if isAwaitingVerification then return this
    val current = handle.timeDraftOf(key.toString)
    val updated = TimeInput.updatedDraft(current, event)
    val isUnchanged = updated.raw == current.raw && updated.hasBadInput == current.hasBadInput
    def observed: CommandFormHandle[S, AuthContext, A] =
      if isUnchanged then copy(handle = handle.presentTimeDraft(key, updated))
      else copy(handle = handle.setTimeDraft(key, updated), confirmed = false)
    if !TimeInput.isCurrent(event, handle.inputRevisions.current(key.toString)) then this
    else
      event match
        case TimeInput.Event.Ignored => this
        case TimeInput.Event.Focused(_) =>
          if updated == current then this
          else copy(handle = handle.captureTimeFocus(key, updated))
        case TimeInput.Event.Edited(_) => observed
        case TimeInput.Event.Validated(_) if isAsSent(key) => this
        case TimeInput.Event.Validated(_) =>
          val checked = if isStaleCheck(key, updated.hasBadInput) then this else observed
          val next = checked.settledField(key.field)
          next.copy(handle = next.handle.leaveEndpoint(key).validateField(key.field))

  inline def setTimeInput(
      inline selector: A => LocalTime | Option[LocalTime],
      event: TimeInput.Event
  )(using FormSchema[A]): CommandFormHandle[S, AuthContext, A] =
    setTimeInput(FormPath.select(selector), event)

  /** `Edited` keeps provisional input quiet; `Validated` shows at most one error for the field: an
    * unreadable end at once, and the whole interval once each end holds text or was left. Submit
    * always checks the whole interval. An unchanged check retains earlier submit, record or server
    * feedback until either end changes.
    */
  def setDateTimeIntervalInput(
      field: FormPath[A, DateTimeInterval | Option[DateTimeInterval]],
      event: DateTimeIntervalInput.Event
  )(using FormSchema[A]): CommandFormHandle[S, AuthContext, A] =
    observeDateTime(summon[FormSchema[A]].form.endpointKey(field.name, event.endpoint), event.input)

  inline def setDateTimeIntervalInput(
      inline selector: A => DateTimeInterval | Option[DateTimeInterval],
      event: DateTimeIntervalInput.Event
  )(using FormSchema[A]): CommandFormHandle[S, AuthContext, A] =
    setDateTimeIntervalInput(FormPath.select(selector), event)

  /** Apply a `DateIntervalInput` event; the same rules as `setDateTimeIntervalInput`. */
  def setDateIntervalInput(
      field: FormPath[A, DateInterval | Option[DateInterval]],
      event: DateIntervalInput.Event
  )(using FormSchema[A]): CommandFormHandle[S, AuthContext, A] =
    observeDate(summon[FormSchema[A]].form.endpointKey(field.name, event.endpoint), event.input)

  inline def setDateIntervalInput(
      inline selector: A => DateInterval | Option[DateInterval],
      event: DateIntervalInput.Event
  )(using FormSchema[A]): CommandFormHandle[S, AuthContext, A] =
    setDateIntervalInput(FormPath.select(selector), event)

  /** Apply a `MonthIntervalInput` event; the same rules as `setDateTimeIntervalInput`. */
  def setMonthIntervalInput(
      field: FormPath[A, MonthInterval | Option[MonthInterval]],
      event: MonthIntervalInput.Event
  )(using FormSchema[A]): CommandFormHandle[S, AuthContext, A] =
    observeMonth(summon[FormSchema[A]].form.endpointKey(field.name, event.endpoint), event.input)

  inline def setMonthIntervalInput(
      inline selector: A => MonthInterval | Option[MonthInterval],
      event: MonthIntervalInput.Event
  )(using FormSchema[A]): CommandFormHandle[S, AuthContext, A] =
    setMonthIntervalInput(FormPath.select(selector), event)

  /** Apply a `TimeOfDayIntervalInput` event; the same rules as `setDateTimeIntervalInput`. */
  def setTimeOfDayIntervalInput(
      field: FormPath[A, TimeOfDayInterval | Option[TimeOfDayInterval]],
      event: TimeOfDayIntervalInput.Event
  )(using FormSchema[A]): CommandFormHandle[S, AuthContext, A] =
    observeTime(summon[FormSchema[A]].form.endpointKey(field.name, event.endpoint), event.input)

  inline def setTimeOfDayIntervalInput(
      inline selector: A => TimeOfDayInterval | Option[TimeOfDayInterval],
      event: TimeOfDayIntervalInput.Event
  )(using FormSchema[A]): CommandFormHandle[S, AuthContext, A] =
    setTimeOfDayIntervalInput(FormPath.select(selector), event)

  private def observeDate(key: DraftKey, event: DateInput.Event)(using
      FormSchema[A]
  ): CommandFormHandle[S, AuthContext, A] =
    if isAwaitingVerification then return this
    def observe(draft: DateDraft, shouldValidate: Boolean) =
      val isSameValue = draft.committed == handle.dateDraftOf(key.toString).committed
      val presented =
        if isSameValue then copy(handle = handle.presentNativeDraft(key, draft.mode)) else this
      presented.observeNative(key, isSameValue, draft.raw, draft.mode, shouldValidate)
    event match
      case DateInput.Event.Ignored => this
      case DateInput.Event.Edited(draft) => observe(draft, shouldValidate = false)
      case DateInput.Event.Validated(draft) =>
        observe(handle.dateDraftOf(key.toString).onValidation(draft), shouldValidate = true)

  private def observeDateTime(key: DraftKey, event: DateTimeInput.Event)(using
      FormSchema[A]
  ): CommandFormHandle[S, AuthContext, A] =
    if isAwaitingVerification then return this
    def observe(draft: DateTimeDraft, shouldValidate: Boolean) =
      val isUnchanged = draft == handle.dateTimeDraftOf(key.toString)
      val mode = NativeDraftMode.of(draft.hasBadInput)
      observeNative(key, isUnchanged, draft.raw, mode, shouldValidate)
    event match
      case DateTimeInput.Event.Ignored => this
      case DateTimeInput.Event.Edited(draft) => observe(draft, shouldValidate = false)
      case DateTimeInput.Event.Validated(draft) =>
        observe(handle.dateTimeDraftOf(key.toString).onValidation(draft), shouldValidate = true)

  private def observeMonth(key: DraftKey, event: MonthInput.Event)(using
      FormSchema[A]
  ): CommandFormHandle[S, AuthContext, A] =
    if isAwaitingVerification then return this
    def observe(draft: MonthDraft, shouldValidate: Boolean) =
      val isSameValue = draft.isSameCommitted(handle.monthDraftOf(key.toString))
      val presented =
        if isSameValue then copy(handle = handle.presentNativeDraft(key, draft.mode)) else this
      presented.observeNative(key, isSameValue, draft.raw, draft.mode, shouldValidate)
    event match
      case MonthInput.Event.Ignored => this
      case MonthInput.Event.Edited(draft) => observe(draft, shouldValidate = false)
      case MonthInput.Event.Validated(draft) =>
        observe(handle.monthDraftOf(key.toString).onValidation(draft), shouldValidate = true)

  private def observeWeek(key: DraftKey, event: WeekInput.Event)(using
      FormSchema[A]
  ): CommandFormHandle[S, AuthContext, A] =
    if isAwaitingVerification then return this
    def observe(draft: WeekDraft, shouldValidate: Boolean) =
      val isUnchanged = draft == handle.weekDraftOf(key.toString)
      val mode = NativeDraftMode.of(draft.hasBadInput)
      observeNative(key, isUnchanged, draft.raw, mode, shouldValidate)
    event match
      case WeekInput.Event.Ignored => this
      case WeekInput.Event.Edited(draft) => observe(draft, shouldValidate = false)
      case WeekInput.Event.Validated(draft) =>
        observe(handle.weekDraftOf(key.toString).onValidation(draft), shouldValidate = true)

  private def observeNative(
      key: DraftKey,
      isUnchanged: Boolean,
      raw: String,
      mode: Option[NativeDraftMode],
      shouldValidate: Boolean
  )(using FormSchema[A]): CommandFormHandle[S, AuthContext, A] =
    if isAwaitingVerification || (shouldValidate && isAsSent(key)) then return this
    val hasBadInput = mode.contains(NativeDraftMode.BadInput)
    val isKept =
      isUnchanged && (shouldValidate || !hasBadInput || handle.errorsOf(key.field).isEmpty)
    val observed =
      if isKept || (shouldValidate && isStaleCheck(key, hasBadInput)) then this
      else copy(handle = handle.setNativeDraft(key, raw, mode), confirmed = false)
    if shouldValidate then
      val settled = observed.settledField(key.field)
      settled.copy(handle = settled.handle.leaveEndpoint(key).validateField(key.field))
    else observed

  // A locked field still reports Enter and blur, and may already be cleared.
  private def isAsSent(key: DraftKey): Boolean =
    submitting && submission.exists { sent =>
      val sentEdits = if resetOnConfirm then Map.empty else sent.edits
      handle.edits.get(key.toString) == sentEdits.get(key.toString)
    }

  // An unedited row field's blur may report a stale row value, not an edit
  private def isStaleCheck(key: DraftKey, hasBadInput: Boolean)(using FormSchema[A]): Boolean =
    !hasBadInput && handle.isUntouchedRowField(key.field)

  /** A rejected event retains the draft but blocks parse and submit until an explicit correction.
    * The browser's missing-choice rejection changes only this field's feedback, as in `setInput`,
    * and leaves an earlier rejected selection in place; one from an editor rendered before a reset
    * or replacement changes nothing. When the field holds a value its choices do not offer, that
    * rejection refuses it with `INVALID_SELECT_VALUE`, as `submit` with choices does. Apply the
    * result to the current handle so concurrent edits remain intact.
    */
  def setSelectInput[B](
      field: FormPath[A, B],
      observation: Select.Observation[String]
  )(using FormSchema[A], SingleDraft[B]): CommandFormHandle[S, AuthContext, A] =
    if isAwaitingVerification then return this
    observation.intent match
      case Select.Observation.Intent.Choice(Right(Some(raw))) =>
        chooseDraft(field.name, raw).settledField(field.name)
      case Select.Observation.Intent.Choice(Right(None)) =>
        chooseDraft(field.name, "").settledField(field.name)
      case Select.Observation.Intent.Choice(Left(SelectError.InvalidSelection)) =>
        copy(handle = handle.rejectSelect(field.name), confirmed = false)
      case Select.Observation.Intent.ValidateMissing(revision) =>
        if handle.inputRevisions.current(field.name) != revision ||
          handle.rejectedSelectFields.contains(field.name)
        then this
        else if handle.draftOrDefault(field.name).isEmpty then
          copy(handle = handle.validateNative(field.name, NativeRejection.Missing))
        else copy(handle = handle.rejectSelect(field.name), confirmed = false)
      case Select.Observation.Intent.Accepted(revision) =>
        if handle.inputRevisions.current(field.name) != revision then this
        else copy(handle = handle.retireNativeError(field.name))

  inline def setSelectInput[B](
      inline selector: A => B,
      observation: Select.Observation[String]
  )(using FormSchema[A], SingleDraft[B]): CommandFormHandle[S, AuthContext, A] =
    setSelectInput(FormPath.select(selector), observation)

  /** Configure time bounds and step that are rechecked before command emission. */
  def withTimeRules(
      field: FormPath[A, LocalTime | Option[LocalTime]],
      rules: TimeRules
  ): CommandFormHandle[S, AuthContext, A] =
    if isAwaitingVerification then return this
    copy(handle = handle.withTimeRules(field, rules))

  inline def withTimeRules(
      inline selector: A => LocalTime | Option[LocalTime],
      rules: TimeRules
  ): CommandFormHandle[S, AuthContext, A] =
    withTimeRules(FormPath.select(selector), rules)

  def setValue[B, V](field: FormPath[A, B], value: V)(using
      V <:< B,
      FormField[B]
  ): CommandFormHandle[S, AuthContext, A] =
    if isAwaitingVerification then return this
    val next = copy(
      handle = handle.setValue(field, value),
      confirmed = false
    )

    next.synchronizeFileInput(field.name)

  inline def setValue[B, V](inline selector: A => B, value: V)(using
      V <:< B,
      FormField[B]
  ): CommandFormHandle[S, AuthContext, A] =
    setValue(FormPath.select(selector), value)

  /** Set a field to the `value` a person picked, whatever the control: a radio group, a checkbox, a
    * switch, a button. [[setValue]] says instead that the page shows a stored value, and the save
    * then misses what someone else changed before it.
    */
  def chooseValue[B, V](field: FormPath[A, B], value: V)(using
      FormSchema[A],
      V <:< B,
      FormField[B]
  ): CommandFormHandle[S, AuthContext, A] =
    if isAwaitingVerification then this
    else chosenIn(field.name, setValue(field, value)).settledField(field.name)

  inline def chooseValue[B, V](inline selector: A => B, value: V)(using
      FormSchema[A],
      V <:< B,
      FormField[B]
  ): CommandFormHandle[S, AuthContext, A] =
    chooseValue(FormPath.select(selector), value)

  /** Requires a required numeric schema field with no Slider registration; otherwise throws. The
    * slider replaces the field's number input. An existing edit wins for the live value; an
    * existing default wins for reset, otherwise the chosen live value becomes the default.
    */
  def registerSlider(
      field: FormPath[A, Double],
      rules: SliderRules,
      evaluator: SliderRangeEvaluator
  )(using
      formSchema: FormSchema[A]
  ): CommandFormHandle[S, AuthContext, A] =
    if isAwaitingVerification then return this
    val fieldName = field.name
    require(!sliderRegistrations.contains(fieldName), s"Slider already registered for $fieldName")
    val schemaField = formSchema.form
      .field(fieldName)
      .getOrElse(
        throw new IllegalArgumentException(s"Slider field not found: $fieldName")
      )
    val default = schemaField.fieldDef match
      case FieldDef.Num(true, _, value) => value.map(_.toString)
      case _ =>
        throw new IllegalArgumentException(
          s"Slider field must be a required number: $fieldName"
        )
    val raw = handle.drafts.getOrElse(
      fieldName,
      default.getOrElse(SliderRules.format(evaluator.nativeDefault(rules)))
    )
    val seeded: FormHandle[A] =
      if handle.defaultDrafts.contains(fieldName) then handle
      else handle.copy(defaultDrafts = handle.defaultDrafts.updated(fieldName, raw))
    copy(
      handle = seeded,
      sliderRegistrations =
        sliderRegistrations.updated(fieldName, SliderRegistration(rules, evaluator))
    )

  inline def registerSlider(
      inline selector: A => Double,
      rules: SliderRules,
      evaluator: SliderRangeEvaluator
  )(using
      FormSchema[A]
  ): CommandFormHandle[S, AuthContext, A] =
    registerSlider(FormPath.select(selector), rules, evaluator)

  /** A registered field is required; recheck its draft without changing reset value. */
  def withSliderRules(
      field: FormPath[A, Double],
      rules: SliderRules
  ): CommandFormHandle[S, AuthContext, A] =
    if isAwaitingVerification then return this
    val registration = sliderRegistrations.getOrElse(
      field.name,
      throw new IllegalArgumentException(s"Slider not registered for ${field.name}")
    )
    copy(sliderRegistrations =
      sliderRegistrations.updated(field.name, registration.copy(rules = rules))
    )

  inline def withSliderRules(
      inline selector: A => Double,
      rules: SliderRules
  ): CommandFormHandle[S, AuthContext, A] =
    withSliderRules(FormPath.select(selector), rules)

  private def selectionOf(field: String): Option[SliderSelection] =
    sliderRegistrations.get(field).map { registration =>
      SliderSelection.fromRaw(
        handle.drafts.get(field),
        handle.hasBadInput(field),
        registration.rules,
        registration.evaluator
      )
    }

  /** Read a registered field; an unregistered field is a programming error. */
  def sliderSelection(field: FormPath[A, Double]): SliderSelection =
    selectionOf(field.name).getOrElse(
      throw new IllegalArgumentException(s"Slider rules not registered for ${field.name}")
    )

  /** Recheck a registered field's draft against its current native range rules. */
  def sliderResult(field: FormPath[A, Double]): Either[SliderError, Double] =
    sliderSelection(field).result

  /** Apply to the current registered form; a same-value valid observation keeps external feedback.
    */
  def setSliderInput(
      field: FormPath[A, Double],
      observation: SliderObservation
  ): CommandFormHandle[S, AuthContext, A] =
    if isAwaitingVerification then return this
    observation match
      case SliderObservation.Ignored => this
      case SliderObservation.Selected(raw, hasBadInput) =>
        val current = sliderSelection(field)
        if current.updated(observation) eq current then this
        else
          copy(
            handle = handle.setNativeDraft(DraftKey.Whole(field.name), raw, hasBadInput),
            confirmed = false
          )

  inline def setSliderInput(
      inline selector: A => Double,
      observation: SliderObservation
  ): CommandFormHandle[S, AuthContext, A] =
    setSliderInput(FormPath.select(selector), observation)

  private def currentSliderFailures: List[ValidationError.Field] =
    sliderRegistrations.keys.toList.sorted.flatMap { field =>
      selectionOf(field).flatMap(_.result.left.toOption).map(_.atField(field))
    }

  /** Throws unless `field` is a numeric schema field without a slider. */
  private[marcel] def numberField(field: String)(using
      formSchema: FormSchema[A]
  ): (FieldDef.Num, List[FieldConstraint]) =
    require(!sliderRegistrations.contains(field), s"Slider already registered for $field")
    formSchema.form.field(field) match
      case Some(SchemaFormField(_, definition: FieldDef.Num, constraints)) =>
        (definition, constraints)
      case _ => throw new IllegalArgumentException(s"Number field required: $field")

  /** Apply to the current owner; throws for a non-numeric or slider field. Editing stays quiet;
    * validation checks only this field against the schema. Unchanged valid observations retain
    * record and server errors.
    */
  def setNumberInput[B](field: FormPath[A, B], event: NumberInput.Event)(using
      FormSchema[A]
  ): CommandFormHandle[S, AuthContext, A] =
    if isAwaitingVerification then return this
    val _ = numberField(field.name)
    val key = DraftKey.Whole(field.name)
    def observe(draft: NumberDraft, shouldValidate: Boolean) =
      val isUnchanged = draft == handle.numberDraftOf(field.name)
      val mode = NativeDraftMode.of(draft.hasBadInput)
      observeNative(key, isUnchanged, draft.raw, mode, shouldValidate)
    event match
      case NumberInput.Event.Ignored => this
      case NumberInput.Event.Edited(draft) => observe(draft, shouldValidate = false)
      case NumberInput.Event.Validated(draft) =>
        observe(handle.numberDraftOf(field.name).onValidation(draft), shouldValidate = true)

  inline def setNumberInput[B](inline selector: A => B, event: NumberInput.Event)(using
      FormSchema[A]
  ): CommandFormHandle[S, AuthContext, A] =
    setNumberInput(FormPath.select(selector), event)

  def withErrors(errors: List[ValidationError]): CommandFormHandle[S, AuthContext, A] =
    copy(handle = handle.withErrors(errors), fieldRefusal = None)

  // Every Defect renders the same sentence.
  private def rejectionsOf(args: Option[A], errors: List[OperationError]): List[Rejection[A]] =
    val firstDefect = errors.indexWhere(_.isDefect)
    val withOneDefect = errors.zipWithIndex.collect {
      case (error, index) if !error.isDefect || index == firstDefect => error
    }
    args.fold(withOneDefect.map(Rejection.of[A](_)))(
      Rejection.shownBy(spec, _, withOneDefect, HookFailures.report)
    )

  private def withRejections(rejections: List[Rejection[A]]): CommandFormHandle[S, AuthContext, A] =
    val (general, marked) = rejections.partitionMap(rejection =>
      MarkedRefusal
        .of(rejection)
        .toRight(ValidationError.Form(ValidationCode.fromServer(rejection.code), rejection.message))
    )
    copy(handle = handle.withRefusals(marked, general))

  private[marcel] def unshown(
      refusal: FieldRefusal,
      fields: Set[String]
  ): CommandFormHandle[S, AuthContext, A] =
    if !fieldRefusal.exists(_ eq refusal) then this
    else copy(handle = handle.withRefusalsOutside(fields))

  def clearErrors: CommandFormHandle[S, AuthContext, A] =
    copy(
      handle = handle.clearErrors,
      fileInputs = fileInputs.view.mapValues(_.clearFeedback).toMap,
      fieldRefusal = None
    )

  def reset: CommandFormHandle[S, AuthContext, A] =
    val next = copy(
      handle = handle.reset,
      lastReqId = None,
      submission = None,
      pendingEdits = None,
      confirmed = false,
      fieldRefusal = None
    )

    fileInputs.keys.foldLeft(next)((current, field) => current.synchronizeFileInput(field))

  def parse(using formSchema: FormSchema[A]): Either[List[ValidationError], A] =
    val sliderFailures = currentSliderFailures
    val files = fileFailures
    val implied = impliedFileErrors(files)
    val colors = colorFailures
    val invalidColors = colors.map(_.field).toSet
    val inputFailures = (sliderFailures ++ files ++ colors)
      .filterNot(failure => handle.isUntouchedRowField(failure.field))
    handle.parse(using formSchema) match
      case Right(args) if inputFailures.isEmpty => Right(args)
      case Right(_) => Left(inputFailures)
      case Left(schemaErrors) =>
        val remaining = schemaErrors.filterNot {
          case error if implied.contains(error) => true
          case ValidationError.Field(field, _, _) if invalidColors.contains(field) => true
          case error @ ValidationError.Field(field, code, _) =>
            sliderFailures.contains(error) || selectionOf(field).exists { selection =>
              selection.result match
                case Left(SliderError.Missing) => code == ValidationCode.RequiredFieldMissing
                case Left(SliderError.Invalid) =>
                  code == ValidationCode.RequiredFieldMissing ||
                  code == ValidationCode.TypeMismatch || code == ValidationCode.InvalidNumber
                case _ => false
            }
          case _ => false
        }
        Left((inputFailures ++ remaining).distinct)

  def validate(using formSchema: FormSchema[A]): CommandFormHandle[S, AuthContext, A] =
    val schemaValidated = handle.validate
    val recordInputFields = fileInputs.keySet.filter { field =>
      formSchema.form.coerceField(field, handle.valueOf(field), handle.locale).isRight
    }
    val implied = impliedFileErrors(fileFailures)
    val fieldErrors = schemaValidated.errors.view
      .mapValues(_.filterNot(implied.contains))
      .toMap
      .filter(_._2.nonEmpty)
    val validated = schemaValidated.copy(
      ownErrors = fieldErrors,
      errorOrigins =
        schemaValidated.errorOrigins.filter((field, _) => fieldErrors.contains(field)).map {
          case (field, origin) =>
            field -> (if recordInputFields.contains(field) then FormErrorOrigin.Record else origin)
        }
    )
    val retainedFields =
      currentSliderFailures.iterator
        .map(_.field)
        .filter { field =>
          handle.hasExternalError(field) && !validated.errors.contains(field)
        }
        .toSet
    val nativeValidated = copy(
      handle = validated.copy(
        ownErrors = validated.ownErrors ++
          handle.ownErrors.filter((field, _) => retainedFields.contains(field)),
        errorOrigins = validated.errorOrigins ++ retainedFields.map(_ -> FormErrorOrigin.External),
        markedRefusals = handle.markedRefusals.filter(_.fields.exists(retainedFields.contains))
      )
    )

    fileInputs.keys.foldLeft(nativeValidated)((current, field) => current.validateFileField(field))

  /** On a form with a `Patch` argument, each `Patch` carries only the fields edited away from their
    * row: an emptied optional field clears it, an emptied required one is an error. Such a form
    * without [[hasEdits]] emits no command. After a save is refused as an edit [[conflict]], the
    * next one confirms it; a submit within a second of the refusal is taken for a double click and
    * emits nothing.
    */
  def submit(using
      FormSchema[A]
  ): (CommandFormHandle[S, AuthContext, A], PageEffect[Nothing, S, AuthContext]) =
    submitChecked(Nil, _ => Nil)

  /** Runs the spec's client authorization first; the server decides. A form with a `Patch` argument
    * binds its rows from `db` and emits nothing while a row is pending or gone.
    */
  def submit(
      actor: Option[User],
      db: TypedDb[S],
      authContext: AuthContext
  )(using
      FormSchema[A]
  ): (CommandFormHandle[S, AuthContext, A], PageEffect[Nothing, S, AuthContext]) =
    submitBound(Nil, actor, db, authContext)

  /** Whether the form holds an edit. On a form with a `Patch` argument, an edit that reads as its
    * row's value does not count.
    */
  def hasEdits(using FormSchema[A]): Boolean = settledEdits.handle.edits.nonEmpty

  private def settledEdits(using FormSchema[A]): CommandFormHandle[S, AuthContext, A] =
    if handle.isEditForm then copy(handle = handle.settledAll) else this

  private def submitBound(
      choices: List[FieldChoices[A]],
      actor: Option[User],
      db: TypedDb[S],
      authContext: AuthContext
  )(using
      FormSchema[A]
  ): (CommandFormHandle[S, AuthContext, A], PageEffect[Nothing, S, AuthContext]) =
    bind(db) match
      case SliceOne.Found(bound) =>
        bound.submitChecked(choices, args => spec.authorize(args, actor, db, authContext))
      case SliceOne.Pending | SliceOne.Absent => (this, PageEffect.None)

  private def submitChecked(
      choices: List[FieldChoices[A]],
      authorize: A => List[OperationError]
  )(using
      FormSchema[A]
  ): (CommandFormHandle[S, AuthContext, A], PageEffect[Nothing, S, AuthContext]) =
    if submitting then (this, PageEffect.None)
    else submission.fold(settledEdits.submitFresh(choices, authorize))(resubmit)

  private def submitFresh(
      choices: List[FieldChoices[A]],
      authorize: A => List[OperationError]
  )(using
      FormSchema[A]
  ): (CommandFormHandle[S, AuthContext, A], PageEffect[Nothing, S, AuthContext]) =
    if handle.isEditForm && handle.edits.isEmpty then (this, PageEffect.None)
    else
      refuseUnoffered(choices).getOrElse {
        parse match
          case Right(args) if handle.hasEditConflict && editConflict.exists(_.isUnread(args)) =>
            (this, PageEffect.None)
          case Right(args) =>
            authorize(args) match
              case Nil => dispatch(args)
              case accessErrors =>
                (
                  withRejections(rejectionsOf(Some(args), accessErrors))
                    .settleRefusal(isOutdatedPage = false),
                  PageEffect.None
                )
          case Left(_) => (failedSubmit, PageEffect.None)
      }

  /** Submit a form with one select, refusing a value outside `choices`, the choices its
    * `FormUi.select` shows. A value missing from them or disabled there, whether a draft or the
    * schema default, rejects the selection with `INVALID_SELECT_VALUE` and emits no command, until
    * the user chooses again. A blank field submits as usual.
    *
    * ```scala
    * val (assign, effect) = m.assign.submit(_.assigneeId, choices)
    * ```
    */
  inline def submit[B, C](inline selector: A => B, choices: NonEmptyList[SelectOption[C]])(using
      FormSchema[A],
      SelectChoice[B, C]
  ): (CommandFormHandle[S, AuthContext, A], PageEffect[Nothing, S, AuthContext]) =
    submit(NonEmptyList.one(choicesFor(selector, choices)))

  inline def submit[B, C](
      inline selector: A => B,
      choices: NonEmptyList[SelectOption[C]],
      actor: Option[User],
      db: TypedDb[S],
      authContext: AuthContext
  )(using
      FormSchema[A],
      SelectChoice[B, C]
  ): (CommandFormHandle[S, AuthContext, A], PageEffect[Nothing, S, AuthContext]) =
    submit(NonEmptyList.one(choicesFor(selector, choices)), actor, db, authContext)

  /** Submit a form with several selects, refusing any value outside its field's choices.
    *
    * ```scala
    * m.review.submit(
    *   NonEmptyList.of(
    *     m.review.choicesFor(_.assigneeId, assignees),
    *     m.review.choicesFor(_.reviewerId, reviewers)
    *   )
    * )
    * ```
    */
  def submit(choices: NonEmptyList[FieldChoices[A]])(using
      FormSchema[A]
  ): (CommandFormHandle[S, AuthContext, A], PageEffect[Nothing, S, AuthContext]) =
    submitChecked(choices.toList, _ => Nil)

  def submit(
      choices: NonEmptyList[FieldChoices[A]],
      actor: Option[User],
      db: TypedDb[S],
      authContext: AuthContext
  )(using
      FormSchema[A]
  ): (CommandFormHandle[S, AuthContext, A], PageEffect[Nothing, S, AuthContext]) =
    submitBound(choices.toList, actor, db, authContext)

  /** One select field's choices, for `submit` on a form with several selects. */
  def choicesFor[B, C](field: FormPath[A, B], choices: NonEmptyList[SelectOption[C]])(using
      choice: SelectChoice[B, C]
  ): FieldChoices[A] =
    FieldChoices(field.name, choice.wires(choices, handle.locale))

  inline def choicesFor[B, C](inline selector: A => B, choices: NonEmptyList[SelectOption[C]])(using
      SelectChoice[B, C]
  ): FieldChoices[A] =
    choicesFor(FormPath.select(selector), choices)

  private def refuseUnoffered(choices: List[FieldChoices[A]])(using
      FormSchema[A]
  ): Option[(CommandFormHandle[S, AuthContext, A], PageEffect[Nothing, S, AuthContext])] =
    val refused = choices
      .filterNot(offer =>
        handle.isUntouchedRowField(offer.field) ||
          offer.canHold(handle.draftOrDefault(offer.field))
      )
      .map(_.field)
    Option.when(refused.nonEmpty) {
      val rejected = copy(handle = refused.foldLeft(handle)(_.rejectSelect(_)))
      (rejected.failedSubmit, PageEffect.None)
    }

  private def failedSubmit(using FormSchema[A]): CommandFormHandle[S, AuthContext, A] =
    validate.settleRefusal(isOutdatedPage = false)

  private def settleRefusal(isOutdatedPage: Boolean): CommandFormHandle[S, AuthContext, A] =
    val settled = notSubmitting
      .copy(lastReqId = None, submission = None, pendingEdits = None, confirmed = false)
    // The next drawing tells anew which fields the page shows.
    val replaced = settled.copy(handle = settled.handle.withRefusalsOutside(Set.empty))
    // An edit conflict has its own notice.
    val fieldErrors = replaced.visibleErrors -- handle.editConflicts.keySet
    val customized =
      fieldErrors.filter((_, errors) => errors.forall(replaced.handle.isCustomized))
    replaced.copy(fieldRefusal =
      FieldRefusal.of(spec.name, fieldErrors.keySet, isOutdatedPage, customized.keySet)
    )

  private def resubmit(
      original: CommandFormHandle.Submission[A]
  ): (CommandFormHandle[S, AuthContext, A], PageEffect[Nothing, S, AuthContext]) =
    val reqId = lastReqId.getOrElse(ClientReqId.fresh())
    val retrying = copy(
      handle = handle.copy(submitting = true),
      submission = Some(original.copy(recovery = Some(CommandRecoveryPhase.Retrying)))
    )
    (retrying, PageEffect.Command(spec, original.args, Some(reqId), original.seen))

  private def dispatch(
      args: A
  )(using
      formSchema: FormSchema[A]
  ): (CommandFormHandle[S, AuthContext, A], PageEffect[Nothing, S, AuthContext]) =
    val reqId = lastReqId.getOrElse(ClientReqId.fresh())
    val seenArguments = CommandFormHandle
      .plainFields(formSchema)
      .flatMap(field => handle.seenArgument(field).map(field.name -> _))
    val patched = PatchConflicts
      .patchesIn(args)
      .flatMap((argument, patch) => patch.fields.keys.map(FormPath.patchField(argument, _)))
    val seen = handle.seenRowFields.filter((path, _) => patched.contains(path)) ++ seenArguments
    val sent = CommandFormHandle.Submission(args, handle.edits, handle.seen, seen, formSchema)
    val submitted = submittedFormFor(reqId).copy(submission = Some(sent))
    (submitted, PageEffect.Command(spec, args, Some(reqId), seen))

  private def submittedFormFor(reqId: ClientReqId): CommandFormHandle[S, AuthContext, A] =
    val cleared = clearErrors
    if resetOnConfirm then
      val pending = cleared.copy(
        handle = cleared.handle.reset.copy(submitting = true),
        lastReqId = Some(reqId),
        pendingEdits = Option.when(cleared.handle.drafts.nonEmpty)(cleared.handle.edits),
        confirmed = false
      )
      fileInputs.keys.foldLeft(pending)((current, field) => current.synchronizeFileInput(field))
    else
      cleared.copy(
        handle = cleared.handle.copy(
          submitting = true,
          editConflicts = Map.empty
        ),
        lastReqId = Some(reqId),
        confirmed = false
      )

  def confirm(clientReqId: ClientReqId): CommandFormHandle[S, AuthContext, A] =
    confirm(clientReqId, compared = None)

  private[marcel] def confirm(
      clientReqId: ClientReqId,
      compared: Option[ComparedArguments]
  ): CommandFormHandle[S, AuthContext, A] =
    if !lastReqId.contains(clientReqId) then this
    else
      val settled =
        if resetOnConfirm then reset
        else
          val saved = if handle.isEditForm then submission.fold(Map.empty)(_.edits) else Map.empty
          val newer = compared.fold(Set.empty)(_.newer.keySet)
          val rebased = submission
            .zip(compared)
            .fold(restingOn(_.fields))((sent, compared) =>
              restingOn(_.fields).showingNewer(sent, shownAfterSave(sent, compared))
            )
          rebased.copy(
            handle = rebased.handle
              .copy(
                submitting = false,
                seen = submission.fold(rebased.handle.seen)(sent =>
                  rebased.handle.seen.saved(sent.plainEdits -- newer, sent.seenFields)
                )
              )
              .withoutSaved(saved),
            lastReqId = None,
            pendingEdits = None,
            submission = None
          )
      settled.copy(confirmed = true)

  def resetAfter(clientReqId: ClientReqId): CommandFormHandle[S, AuthContext, A] =
    if !lastReqId.contains(clientReqId) then this
    else reset

  def reject(
      clientReqId: ClientReqId,
      errors: List[OperationError]
  ): CommandFormHandle[S, AuthContext, A] =
    refuse(clientReqId, errors, isOutdatedPage = false)

  private[marcel] def refuse(
      clientReqId: ClientReqId,
      errors: List[OperationError],
      isOutdatedPage: Boolean
  ): CommandFormHandle[S, AuthContext, A] =
    if !lastReqId.contains(clientReqId) then this
    else
      val (conflicts, others) = rejectionsOf(submission.map(_.args), errors)
        .partition(rejection =>
          rejection.code == FrameworkErrors.EditConflict && rejection.fields.nonEmpty
        )
      restorePendingEdits
        .refusedAsConflict(
          clientReqId,
          conflicts.flatMap(MarkedRefusal.of).flatMap(_.errors),
          errors
        )
        .withRejections(others)
        .settleRefusal(isOutdatedPage)

  def fail(
      clientReqId: ClientReqId,
      code: String = FrameworkErrors.CommandHttpError,
      message: Message = Message(FrameworkCopy.commandHttpError)
  ): CommandFormHandle[S, AuthContext, A] =
    if !lastReqId.contains(clientReqId) then this
    else
      restorePendingEdits
        .withErrors(List(ValidationError.Form(ValidationCode.fromServer(code), message)))
        .settleRefusal(isOutdatedPage = false)

  private[marcel] def recovering(
      clientReqId: ClientReqId,
      phase: CommandRecoveryPhase
  ): CommandFormHandle[S, AuthContext, A] =
    if !lastReqId.contains(clientReqId) then this
    else
      val restored =
        if isAwaitingVerification then this else restorePendingEdits
      restored.copy(
        submission = submission.map(_.copy(recovery = Some(phase))),
        handle = restored.handle.copy(submitting = !phase.canRetry)
      )

  def clearConfirmed: CommandFormHandle[S, AuthContext, A] = copy(confirmed = false)

  private def restorePendingEdits: CommandFormHandle[S, AuthContext, A] =
    val restored = pendingEdits.fold(this)(edits => restoreEdits(edits).restingOn(_.seen))
    submission
      .filter(_ => resetOnConfirm)
      .fold(restored)(sent => restored.copy(handle = restored.handle.copy(seen = sent.seenFields)))

  private def restingOn(
      valuesOf: Patch[?] => Map[String, Json]
  ): CommandFormHandle[S, AuthContext, A] =
    // A save of this tab is known to the server, so the position stays.
    def placed(path: String, value: Json): SeenValue =
      SeenValue(value, submission.flatMap(_.seen.get(path)).map(_.at))
    val rows = submittedValues(valuesOf).foldLeft(handle.editedRows) {
      case (rows, (argument, submitted)) =>
        val values = submitted.map((path, value) => path -> placed(path, value))
        rows.updatedWith(argument)(_.map(row => row.copy(seen = row.seen ++ values)))
    }
    copy(handle = handle.copy(editedRows = rows))

  private def refusedAsConflict(
      clientReqId: ClientReqId,
      fieldErrors: List[ValidationError.Field],
      errors: List[OperationError]
  ): CommandFormHandle[S, AuthContext, A] =
    val refusal = errors.collectFirst {
      case error: OperationError.Conflict if error.code == FrameworkErrors.EditConflict => error
    }
    val seen = submittedValues(_.seen).flatMap(_._2).toMap
    val conflicts =
      fieldErrors.map(error => error.field -> OpenConflict(seen.get(error.field), error))
    val marked = copy(
      handle = handle.copy(editConflicts = conflicts.toMap),
      editConflict = submission
        .zip(refusal)
        .map((sent, error) =>
          EditConflict
            .refused(clientReqId, EditConflict.rowsIn(sent.args), error.message, error.facts)
        )
    )
    submission
      .zip(refusal.flatMap(_.facts))
      .fold(marked)((sent, facts) =>
        marked.showingNewer(sent, facts.compared).explaining(facts.changes, sent)
      )

  private def shownAfterSave(
      sent: CommandFormHandle.Submission[A],
      compared: ComparedArguments
  ): ComparedArguments =
    val names = compared.names.filterNot(handle.seen.wasFilledSince(sent.seenFields, _))
    // An edit form drops what it saved and shows no newer value of it.
    if handle.isEditForm then
      compared.copy(names = names.filterNot(compared.newer.contains), newer = Map.empty)
    else compared.copy(names = names)

  private def showingNewer(
      sent: CommandFormHandle.Submission[A],
      compared: ComparedArguments
  ): CommandFormHandle[S, AuthContext, A] =
    val plainFields = sent.plainFields
    val (unedited, edited) = compared.newer.toList
      .flatMap((name, newer) => plainFields.get(name).map(_ -> newer))
      .partition((field, _) => isAsSent(field, sent))
    val refilled = unedited.foldLeft(this) { case (form, (field, newer)) =>
      form.holdingStored(field, newer, compared.at).synchronizeFileInput(field.name)
    }
    // The page does not show the newer value of a field edited during the save.
    val shown = compared.names.filter(plainFields.contains).diff(edited.map(_._1.name))
    val seen = refilled.handle.seen.restingAt(compared.at, shown)
    refilled.copy(handle = refilled.handle.copy(seen = seen))

  private def explaining(
      changes: List[ConflictFacts.Change],
      sent: CommandFormHandle.Submission[A]
  ): CommandFormHandle[S, AuthContext, A] =
    val explained = changes.foldLeft(handle.editConflicts) { (open, change) =>
      sent.plainFields.get(change.field).fold(open) { field =>
        val message = EditConflictMessage.of(field, change.current, I18n.current)
        open.updatedWith(field.name)(
          _.map(conflict => conflict.copy(error = conflict.error.copy(message = message)))
        )
      }
    }
    copy(handle = handle.copy(editConflicts = explained))

  private def isAsSent(field: SchemaFormField, sent: CommandFormHandle.Submission[A]): Boolean =
    field.draftKeys
      .map(_.toString)
      .forall(key => handle.edits.get(key) == sent.edits.get(key))

  private[marcel] def shownAt(position: EventId): CommandFormHandle[S, AuthContext, A] =
    val seen = handle.seen.shownAt(position)
    val sent = submission.map(sent => sent.copy(seenFields = sent.seenFields.shownAt(position)))
    val isSame = (seen eq handle.seen) &&
      submission.zip(sent).forall((before, after) => before.seenFields eq after.seenFields)
    if isSame then this else copy(handle = handle.copy(seen = seen), submission = sent)

  private def openConflict: Option[EditConflict] = editConflict.filter(_ => handle.hasEditConflict)

  private[marcel] def openEditConflict: Option[ClientReqId] =
    openConflict.map(_.reqId)

  // Each argument with its patch's values, keyed by form path.
  private def submittedValues(
      valuesOf: Patch[?] => Map[String, Json]
  ): List[(String, Map[String, Json])] =
    submission
      .fold(Nil)(sent => PatchConflicts.patchesIn(sent.args))
      .map((argument, patch) =>
        argument -> valuesOf(patch).map((name, json) => FormPath.patchField(argument, name) -> json)
      )

  private def restoreEdits(edits: Map[String, String]): CommandFormHandle[S, AuthContext, A] =
    val restored = copy(handle = handle.restorePendingEdits(edits))
    fileInputs.keys.foldLeft(restored)((current, field) => current.synchronizeFileInput(field))

  private def notSubmitting: CommandFormHandle[S, AuthContext, A] =
    copy(handle = handle.copy(submitting = false))

/** A select field's choices, built with `CommandFormHandle.choicesFor`. */
final class FieldChoices[A] private (
    private[marcel] val field: String,
    private val offered: Set[String]
):
  private[marcel] def canHold(draft: String): Boolean = draft.isEmpty || offered.contains(draft)

object FieldChoices:
  private[marcel] def apply[A](
      field: String,
      wires: NonEmptyList[SelectOption[String]]
  ): FieldChoices[A] =
    new FieldChoices(field, wires.filterNot(_.disabled).map(_.value).toSet)

object CommandFormHandle:
  private[marcel] final case class Submission[A](
      args: A,
      edits: Map[String, String],
      seenFields: SeenFields,
      seen: Map[String, SeenArgument],
      schema: FormSchema[A],
      recovery: Option[CommandRecoveryPhase] = None
  ):
    def plainFields: Map[String, SchemaFormField] =
      CommandFormHandle.plainFields(schema).map(field => field.name -> field).toMap

    def plainEdits: Map[String, Map[String, String]] =
      plainFields.map((name, _) => name -> FormHandle.editsOf(name, edits))

  private def plainFields(schema: FormSchema[?]): List[SchemaFormField] =
    schema.form.fields.filterNot(field => schema.patchFields.contains(field.name))

  def unapply[S, AuthContext, A](form: CommandFormHandle[S, AuthContext, A]) =
    (
      form.spec,
      form.handle,
      form.lastReqId,
      form.resetOnConfirm,
      form.pendingEdits,
      form.confirmed,
      form.sliderRegistrations,
      form.fileInputs,
      form.colorInputOwner,
      form.colorEditors
    )

  def apply[S, AuthContext, A](
      spec: CommandSpec[S, AuthContext, A, Any],
      handle: FormHandle[A]
  )(using formSchema: FormSchema[A]): CommandFormHandle[S, AuthContext, A] =
    val hasColorFields =
      formSchema.form.fields.exists(_.constraints.contains(FieldConstraint.HexColor))
    new CommandFormHandle(
      spec,
      handle,
      colorInputOwner = Option.when(hasColorFields)(new ColorInput.Owner)
    )

  def from[S, AuthContext, A, P](spec: CommandSpec[S, AuthContext, A, P])(using
      formSchema: FormSchema[A]
  ): CommandFormHandle[S, AuthContext, A] =
    CommandFormHandle(spec, FormHandle[A](I18n.inputLocale))

extension [S, AuthContext, A, P](spec: CommandSpec[S, AuthContext, A, P])
  def form(using FormSchema[A]): CommandFormHandle[S, AuthContext, A] =
    CommandFormHandle.from(spec)
