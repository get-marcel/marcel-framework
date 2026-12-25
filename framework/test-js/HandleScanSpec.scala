package marcel.test

import marcel.codec.*
import marcel.core.*
import marcel.forms.*
import marcel.policy.*
import marcel.read.*
import marcel.values.*
import marcel.page.*
import marcel.shell.*
import marcel.i18n.{Catalog, CatalogEntry, FrameworkCopy, Locale, Message, Messages}
import marcel.effects.Clock
import munit.FunSuite
import marcel.i18n.TestMessages

/** `HandleScan.derived[Page]` contract: the shell can deliver command lifecycle events into the
  * `CommandFormHandle` / `ActionHandle` values inside page models without app wiring — handles in
  * the page case's Model (one level deep) and directly on the page case both unlock; events with a
  * foreign reqId change nothing (reference-equal page back).
  */
class HandleScanSpec extends FunSuite:

  final case class AddGuest(email: Email) derives MarcelCodec

  object AddGuestCommand extends CommandSpec[Any, Unit, AddGuest, Unit]:
    def access: AccessRule[Any, Unit, AddGuest, Unit] = AccessRule.public[Any, AddGuest]
    def validate(args: AddGuest, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: AddGuest, db: TypedDb[Any]): List[EventDraft] = Nil

  object RemoveGuestCommand extends CommandSpec[Any, Unit, AddGuest, Unit]:
    def access: AccessRule[Any, Unit, AddGuest, Unit] = AccessRule.public[Any, AddGuest]
    def validate(args: AddGuest, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: AddGuest, db: TypedDb[Any]): List[EventDraft] = Nil

  case class GuestsModel(
      title: String,
      newGuest: CommandFormHandle[Any, Unit, AddGuest],
      remove: ActionHandle[Any, Unit, AddGuest]
  )
  object GuestsModel:
    def initial(form: CommandFormHandle[Any, Unit, AddGuest]): GuestsModel =
      GuestsModel("g", form, RemoveGuestCommand.action)

  enum Page:
    case Guests(model: GuestsModel) extends Page, PublicPage
    case Direct(action: ActionHandle[Any, Unit, AddGuest]) extends Page, PublicPage
    case About extends Page, PublicPage

  val scan: HandleScan[Page] = HandleScan.derived

  val emptyDb: TypedDb[Any] = TypedDb.detached[Any](Map.empty)

  def submittedForm: (CommandFormHandle[Any, Unit, AddGuest], ClientReqId) =
    val form: CommandFormHandle[Any, Unit, AddGuest] =
      AddGuestCommand.form.setDraft("email", "ada@example.com")
    val (submitted, out) = form.submit
    out match
      case PageEffect.Command(_, _, Some(reqId)) => (submitted, reqId)
      case other => fail(s"expected PageEffect.Command, got $other")

  def ranAction: (ActionHandle[Any, Unit, AddGuest], ClientReqId) =
    val handle: ActionHandle[Any, Unit, AddGuest] = RemoveGuestCommand.action
    val (h, out) = handle.run(AddGuest(Email.unsafe("x@y.com")), None, emptyDb, ())
    out match
      case PageEffect.Command(_, _, Some(reqId)) => (h, reqId)
      case other => fail(s"expected PageEffect.Command, got $other")

  test("Confirm unlocks the form inside the page's Model"):
    val (form, reqId) = submittedForm
    assert(form.submitting)
    val page = Page.Guests(GuestsModel.initial(form))
    scan.transform(page, HandleEvent.Confirm(reqId)) match
      case Page.Guests(m) =>
        assert(!m.newGuest.submitting)
        assertEquals(m.newGuest.lastReqId, None)
      case other => fail(s"expected Page.Guests, got $other")

  test("Confirm resets fields when the form declared clearOnConfirm"):
    val form: CommandFormHandle[Any, Unit, AddGuest] =
      AddGuestCommand.form.clearOnConfirm.setDraft("email", "ada@example.com")
    val (submitted, out) = form.submit
    val reqId = out match
      case PageEffect.Command(_, _, Some(r)) => r
      case other => fail(s"expected PageEffect.Command, got $other")
    val page = Page.Guests(GuestsModel.initial(submitted))
    scan.transform(page, HandleEvent.Confirm(reqId)) match
      case Page.Guests(m) =>
        assert(!m.newGuest.submitting)
        assertEquals(m.newGuest.edits, Map.empty)
      case other => fail(s"expected Page.Guests, got $other")

  test("Reject lands errors on the originating form"):
    val (form, reqId) = submittedForm
    val page = Page.Guests(GuestsModel.initial(form))
    val errors = List(
      OperationError.Field(
        "email",
        "TAKEN",
        TestMessages.text("Email already registered")
      )
    )
    scan.transform(page, HandleEvent.Reject(reqId, errors)) match
      case Page.Guests(m) =>
        assert(!m.newGuest.submitting)
        assert(m.newGuest.errorsOf("email").nonEmpty)
      case other => fail(s"expected Page.Guests, got $other")

  test("Fail unlocks an ActionHandle declared directly on the page case"):
    val (action, reqId) = ranAction
    assert(action.pending)
    val page = Page.Direct(action)
    scan.transform(
      page,
      HandleEvent.Fail(reqId, TestMessages.text("network down"))
    ) match
      case Page.Direct(a) =>
        assert(!a.pending)
        assertEquals(a.lastError, Some("network down"))
      case other => fail(s"expected Page.Direct, got $other")

  test("a foreign reqId leaves the page reference-identical (no banner suppression)"):
    val (form, _) = submittedForm
    val page = Page.Guests(GuestsModel.initial(form))
    val after = scan.transform(page, HandleEvent.Confirm(ClientReqId("someone-else")))
    assert(after.asInstanceOf[AnyRef] eq page.asInstanceOf[AnyRef])

  test("parameterless cases pass through untouched"):
    val after = scan.transform(Page.About, HandleEvent.Confirm(ClientReqId("x")))
    assertEquals(after, Page.About)

  test("ActionHandle.run is a no-op while pending (debounce-by-lock)"):
    val (action, _) = ranAction
    val (again, out) = action.run(AddGuest(Email.unsafe("x@y.com")), None, emptyDb, ())

    assertEquals(out, PageEffect.None)
    assert(again.asInstanceOf[AnyRef] eq action.asInstanceOf[AnyRef])

  test("Confirm flips the form's one-shot `confirmed`; editing again dismisses it"):
    val (form, reqId) = submittedForm
    assert(!form.confirmed)
    val confirmedForm = form.confirm(reqId)
    assert(confirmedForm.confirmed)
    assert(!confirmedForm.setDraft("email", "b@c.d").confirmed)

  test("Confirm keeps `confirmed` through clearOnConfirm's reset"):
    val form: CommandFormHandle[Any, Unit, AddGuest] =
      AddGuestCommand.form.clearOnConfirm.setDraft("email", "ada@example.com")
    val (submitted, out) = form.submit
    val reqId = out match
      case PageEffect.Command(_, _, Some(r)) => r
      case other => fail(s"expected PageEffect.Command, got $other")
    val confirmedForm = submitted.confirm(reqId)
    assert(confirmedForm.confirmed)
    assertEquals(confirmedForm.edits, Map.empty)

  test("Reject never sets `confirmed`; a new submit clears a previous confirmation"):
    val (form, reqId) = submittedForm
    val rejected = form.reject(
      reqId,
      List(OperationError.Field("email", "TAKEN", TestMessages.text("taken")))
    )
    assert(!rejected.confirmed)
    val confirmedForm = form.confirm(reqId)
    val (resubmitted, _) = confirmedForm.setDraft("email", "b@c.d").submit
    assert(!resubmitted.confirmed)

  test("ActionHandle.confirm sets `confirmed`; the next run clears it"):
    val (action, reqId) = ranAction
    val confirmedAction = action.confirm(reqId)
    assert(confirmedAction.confirmed)
    assert(!confirmedAction.pending)
    val (again, _) = confirmedAction.run(AddGuest(Email.unsafe("x@y.com")), None, emptyDb, ())
    assert(!again.confirmed)
    assert(!confirmedAction.clearConfirmed.confirmed)

  test("clearError drops a surfaced error without touching the rest of the handle"):
    val (action, reqId) = ranAction
    val failed = action.fail(reqId, TestMessages.text("network down"))
    assertEquals(failed.lastError, Some("network down"))
    val cleared = failed.clearError
    assertEquals(cleared.lastError, None)
    assertEquals(cleared.pending, failed.pending)
    assertEquals(cleared.lastReqId, failed.lastReqId)
    assertEquals(cleared.confirmed, failed.confirmed)

  //
  // The three `applyTo*` functions are the whole mapping from a shell lifecycle event to the
  // matching handle transition. The scan delivers them; these tests pin the mapping itself,
  // including the cross-kind no-op branches the scan can never exercise on its own (a form never
  // sees a query result, a query never sees a command confirmation).

  final case class GuestSearch(term: String) derives MarcelCodec
  final case class GuestHits(names: List[String]) derives MarcelCodec

  object SearchGuestsQuery extends QuerySpec[Any, Unit, GuestSearch, Unit, GuestHits]:
    def access: AccessRule[Any, Unit, GuestSearch, Unit] = AccessRule.public[Any, GuestSearch]

  def ranQuery: (QueryHandle[Any, Unit, GuestSearch, GuestHits], ClientReqId) =
    val (handle, out) = SearchGuestsQuery.query.run(GuestSearch("ada"), None, emptyDb, ())
    out match
      case PageEffect.Query(_, _, reqId) => (handle, reqId)
      case other => fail(s"expected PageEffect.Query, got $other")

  test("applyToForm maps Confirm to the form's confirmation"):
    val (form, reqId) = submittedForm
    val after = HandleEvent.applyToForm(form, HandleEvent.Confirm(reqId))
    assert(!after.submitting)
    assert(after.confirmed)

  test("applyToForm maps Reject to the form's field errors"):
    val (form, reqId) = submittedForm
    val errors = List(
      OperationError.Field(
        "email",
        "TAKEN",
        TestMessages.text("Email already registered")
      )
    )
    val after = HandleEvent.applyToForm(form, HandleEvent.Reject(reqId, errors))
    assert(!after.submitting)
    assert(!after.confirmed)
    assertEquals(after.errorsOf("email").map(_.code.value), List("TAKEN"))

  test("applyToForm shows several defects as one form error"):
    val (form, reqId) = submittedForm
    val errors = List(
      OperationError.Defect(DefectCode.CaptureSourceFieldMissing, None),
      OperationError.Defect(DefectCode.CaptureSourceFieldMissing, None),
      OperationError.Defect(DefectCode.MissingSecret, None)
    )
    val after = HandleEvent.applyToForm(form, HandleEvent.Reject(reqId, errors))
    assertEquals(after.formErrors.map(_.code.value), List("CAPTURE_SOURCE_FIELD_MISSING"))

  test("applyToForm keeps repeated app errors and their order around a defect"):
    val (form, reqId) = submittedForm
    val slotTaken = OperationError.Form("SLOT_TAKEN", TestMessages.text("Slot taken."))
    val errors = List(
      slotTaken,
      OperationError.Defect(DefectCode.MissingSecret, None),
      slotTaken,
      OperationError.Defect(DefectCode.HandlerThrew, None)
    )
    val after = HandleEvent.applyToForm(form, HandleEvent.Reject(reqId, errors))
    assertEquals(
      after.formErrors.map(_.code.value),
      List("SLOT_TAKEN", "MISSING_SECRET", "SLOT_TAKEN")
    )

  test("applyToForm maps Fail to a form-level error carrying the transport reason"):
    val (form, reqId) = submittedForm
    val after = HandleEvent.applyToForm(
      form,
      HandleEvent.Fail(reqId, TestMessages.text("network down"))
    )
    assert(!after.submitting)
    assertEquals(after.formErrors.map(_.code.value), List("COMMAND_HTTP_ERROR"))

  test("applyToForm keeps the failure as a Message the reader's catalog still translates"):
    // The point of Fail carrying a Message: the shell that detects the transport failure does not
    // render it, so a pre-rendered Portuguese string never ends up as a message SOURCE.
    val (form, reqId) = submittedForm
    val failure = Message(FrameworkCopy.commandOutcomeUnknown)
    val after = HandleEvent.applyToForm(form, HandleEvent.Fail(reqId, failure))
    val ptBr = Messages.of(
      Locale.PtBr,
      Catalog(
        Locale.PtBr,
        Map(FrameworkCopy.commandOutcomeUnknown.key -> CatalogEntry.Text("Falhou o envio.")),
        Map.empty
      )
    )
    assertEquals(after.formErrors.map(error => ptBr(error.message)), List("Falhou o envio."))

  test("applyToAction maps Confirm to the action's confirmation"):
    val (action, reqId) = ranAction
    val after = HandleEvent.applyToAction(action, HandleEvent.Confirm(reqId))
    assert(!after.pending)
    assert(after.confirmed)

  test("applyToAction maps Reject to the action's lastError"):
    val (action, reqId) = ranAction
    val errors = List(
      OperationError.Permission("FORBIDDEN", TestMessages.text("not your guest"))
    )
    val after = HandleEvent.applyToAction(action, HandleEvent.Reject(reqId, errors))
    assert(!after.pending)
    assertEquals(after.lastError, Some("not your guest"))

  test("applyToAction maps Fail to the transport reason"):
    val (action, reqId) = ranAction
    val after = HandleEvent.applyToAction(
      action,
      HandleEvent.Fail(reqId, TestMessages.text("network down"))
    )
    assert(!after.pending)
    assertEquals(after.lastError, Some("network down"))

  test("an action's lastError is the rendered message, not the raw value"):
    val installed = marcel.i18n.I18n.current
    try
      marcel.i18n.I18n.install(
        marcel.i18n.Messages.of(
          marcel.i18n.Locale.PtBr,
          marcel.i18n.Catalog(
            marcel.i18n.Locale.PtBr,
            Map("not your guest" -> marcel.i18n.CatalogEntry.Text("esse convidado não é seu")),
            Map.empty
          )
        )
      )
      val (action, reqId) = ranAction
      val errors = List(
        OperationError.Permission("NOT_OWNER", TestMessages.text("not your guest"))
      )
      val after = HandleEvent.applyToAction(action, HandleEvent.Reject(reqId, errors))
      assertEquals(after.lastError, Some("esse convidado não é seu"))
    finally marcel.i18n.I18n.install(installed)

  test("applyToQuery maps Reject to the query's lastError"):
    val (handle, reqId) = ranQuery
    val errors =
      List(OperationError.Form("SEARCH_DOWN", TestMessages.text("search is down")))
    val after = HandleEvent.applyToQuery(handle, HandleEvent.Reject(reqId, errors))
    assert(!after.isLoading)
    assertEquals(after.lastError, Some("search is down"))
    assertEquals(after.resolvedArgs, None)
    assertEquals(after.resultFor(GuestSearch("ada")), None)

  test("applyToQuery maps Fail to the transport reason"):
    val (handle, reqId) = ranQuery
    val after = HandleEvent.applyToQuery(
      handle,
      HandleEvent.Fail(reqId, TestMessages.text("network down"))
    )
    assert(!after.isLoading)
    assertEquals(after.lastError, Some("network down"))

  test("applyToQuery ignores Confirm — queries resolve, they never confirm"):
    val (handle, reqId) = ranQuery
    val after = HandleEvent.applyToQuery(handle, HandleEvent.Confirm(reqId))
    assert(after eq handle)

  test("a handle nested at depth 3 is a compile error"):
    val errors = compileErrors(
      """
      case class Deep(handle: ActionHandle[Any, Unit, AddGuest])
      case class Mid(deep: Deep, label: String)
      enum BadPage:
        case P(m: Mid)
        case About
      HandleScan.derived[BadPage]
      """
    )
    assert(errors.contains("out of the lifecycle scan's reach"), errors)

  test("a handle inside Option/collections is a compile error"):
    val optionErrors = compileErrors(
      """
      enum BadPage:
        case P(h: Option[ActionHandle[Any, Unit, AddGuest]])
      HandleScan.derived[BadPage]
      """
    )
    assert(optionErrors.contains("out of the lifecycle scan's reach"), optionErrors)
    val listErrors = compileErrors(
      """
      case class RowModel(remove: ActionHandle[Any, Unit, AddGuest])
      case class ListModel(rows: List[RowModel])
      enum BadPage:
        case P(m: ListModel)
      HandleScan.derived[BadPage]
      """
    )
    assert(listErrors.contains("out of the lifecycle scan's reach"), listErrors)
    // Array is neither Iterable nor a Mirror product — it needs its own unreachable-container case.
    val arrayErrors = compileErrors(
      """
      enum BadPage:
        case P(hs: Array[ActionHandle[Any, Unit, AddGuest]])
      HandleScan.derived[BadPage]
      """
    )
    assert(arrayErrors.contains("out of the lifecycle scan's reach"), arrayErrors)

  test("uncertain form recovery preserves original request and arguments across edited drafts"):
    val (submitted, id) = submittedForm
    val waiting =
      submitted.recovering(id, CommandRecoveryPhase.Verifying)
    assert(waiting.submitting)
    val retryable = waiting
      .recovering(id, CommandRecoveryPhase.Retryable)
      .setDraft("email", "replacement@example.com")
    assertEquals(retryable.valueOf("email"), "ada@example.com")
    val (retried, effect) = retryable.submit
    assertEquals(retried.lastReqId, Some(id))
    effect match
      case PageEffect.Command(_, args, Some(requestId)) =>
        assertEquals(requestId, id)
        assertEquals(args: Any, AddGuest(Email.unsafe("ada@example.com")): Any)
      case other => fail(s"expected original command, got $other")
    val confirmed = retried.confirm(id)
    assert(confirmed.confirmed)
    assertEquals(confirmed.formErrors, Nil)
    assertEquals(confirmed.valueOf("email"), "ada@example.com")

  test("late confirmation and rejection cannot settle a replacement form"):
    val (submitted, id) = submittedForm
    val replacement: CommandFormHandle[Any, Unit, AddGuest] =
      AddGuestCommand.form.setDraft("email", "replacement@example.com")
    val page = Page.Guests(GuestsModel.initial(replacement))
    assertEquals(scan.transform(page, HandleEvent.Confirm(id)), page)
    assertEquals(
      scan.transform(
        page,
        HandleEvent.Recovering(id, CommandRecoveryPhase.Retryable)
      ),
      page
    )
    assertEquals(
      submitted
        .recovering(id, CommandRecoveryPhase.Retryable)
        .reject(id, List(OperationError.Form("REFUSED", Message(FrameworkCopy.actionRejected))))
        .lastReqId,
      None
    )

  test("command handles construct and extract positionally, pending edits as an Option"):
    val ActionHandle(spec, false, None, None, false) = RemoveGuestCommand.action: @unchecked
    assertEquals(spec.name, RemoveGuestCommand.name)
    val form = AddGuestCommand.form
    val positionalForm = CommandFormHandle(
      form.spec,
      form.handle,
      None,
      false,
      Some(Map("email" -> "ada@example.com")),
      false,
      form.sliderRegistrations,
      form.fileInputs,
      form.colorInputOwner,
      form.colorEditors
    )
    val CommandFormHandle(_, _, None, false, restored, false, _, _, _, _) =
      positionalForm: @unchecked
    assertEquals(restored, Some(Map("email" -> "ada@example.com")))
