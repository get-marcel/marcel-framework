package marcel.shell

import io.circe.syntax.*
import io.circe.{Decoder, Encoder}
import marcel.codec.MarcelCodec
import marcel.core.*
import marcel.effects.Clock
import marcel.entity.*
import marcel.i18n.{FrameworkCopy, Message}
import marcel.page.*
import marcel.policy.*
import marcel.read.*
import marcel.routes.*
import marcel.rules.*
import marcel.transport.OperationRejectedResponse
import marcel.ui.{
  AlertDialog,
  AlertDialogContent,
  Button,
  Checkbox,
  FormUi,
  Input,
  NumberInput,
  Popover,
  PopoverContent
}
import tyrian.*
import tyrian.Html.*

import scala.scalajs.js.annotation.{JSExport, JSExportTopLevel}

@JSExportTopLevel("PageFocusFixture")
object PageFocusFixture
    extends MarcelTyrianApp[
      PageFocusFixture.Page,
      PageFocusFixture.PageMsg,
      Unit,
      Nothing,
      Any,
      Unit
    ](using new SchemaEntities[Any](Nil), Decoder[Unit], Encoder[Unit]):

  final case class SaveEntryCommand(note: String, amount: String, reason: Option[String])
      derives MarcelCodec
  object SaveEntryCommand extends PublicSpec[SaveEntryCommand]:
    override def validate(args: SaveEntryCommand, db: TypedDb[Any], clock: Clock) =
      if args.note == "Local" then List(refusal("BLOCKED")) else Nil
    override def whenRejectedShows(
        args: SaveEntryCommand,
        rejection: Rejection[SaveEntryCommand]
    ) = rejection.code match
      case "BLOCKED" => rejection.at(_.amount, _.note)
      case "REASON_MISSING" => rejection.at(_.reason, _.note)
      case "REASON_HIDDEN" => rejection.at(_.reason)
      case "BROKEN" => throw IllegalStateException("broken")
      case _ => rejection

  private def refusal(code: String): OperationError =
    OperationError.Conflict(None, code, Message(FrameworkCopy.actionRejected))

  final case class AddTagCommand(tag: String) derives MarcelCodec
  object AddTagCommand extends PublicSpec[AddTagCommand]

  final case class SetLimitCommand(limit: Int) derives MarcelCodec
  object SetLimitCommand extends PublicSpec[SetLimitCommand]

  final case class UndoLinkCommand(link: String) derives MarcelCodec
  object UndoLinkCommand extends PublicSpec[UndoLinkCommand]

  trait PublicSpec[A] extends CommandSpec[Any, Unit, A, Unit]:
    def access: AccessRule[Any, Unit, A, Unit] = AccessRule.public[Any, A]
    def validate(args: A, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: A, db: TypedDb[Any]): List[EventDraft] = Nil

  final case class LedgerModel(
      isEntryOpen: Boolean = false,
      isEntryPreviewed: Boolean = false,
      entry: CommandFormHandle[Any, Unit, SaveEntryCommand] = SaveEntryCommand.form,
      saves: Int = 0,
      addTag: CommandFormHandle[Any, Unit, AddTagCommand] = AddTagCommand.form.clearOnConfirm,
      setLimit: CommandFormHandle[Any, Unit, SetLimitCommand] = SetLimitCommand.form.clearOnConfirm,
      links: List[String] = List("phone", "rent", "power", "water"),
      approved: Set[String] = Set.empty,
      menuOf: Option[String] = None,
      deleting: Option[String] = None,
      isClosed: Boolean = false,
      isLimitSet: Boolean = false,
      undoing: String = "",
      undo: ActionHandle[Any, Unit, UndoLinkCommand] = UndoLinkCommand.action
  )

  enum Page[+M]:
    case Ledger(model: LedgerModel) extends Page[LedgerModel], PublicPage

  enum PageMsg:
    case EntryToggled
    case EntryPreviewToggled
    case NoteEdited(observation: Input.Observation)
    case AmountEdited(observation: Input.Observation)
    case SaveClicked
    case TagEdited(observation: Input.Observation)
    case TagSubmitted
    case LimitEdited(event: NumberInput.Event)
    case LimitSubmitted
    case ApproveClicked(link: String)
    case MenuToggled(link: String)
    case DeleteClicked(link: String)
    case CloseClicked
    case UndoClicked(link: String)
    case Ignored

  type Out[M] = (M, PageEffect[PageMsg, Any, Unit])

  val initialPage: Page[Any] = Page.Ledger(LedgerModel())
  val initialAppState: Unit = ()
  val readPolicy: ReadPolicy.Aux[Any, Unit] = ReadPolicy.unsafeUnfiltered
  val invariants: InvariantSet = InvariantSet.empty
  val pageTiers: PageTiers[Page[Any]] = PageTiers.unsafe[Page[Any]]()
  val handleLifecycle: HandleScan[Page[Any]] = HandleScan.derived
  final val routes = Routes[Page[Any]](
    Route.static[Page.Ledger]("/index.html")(Page.Ledger(LedgerModel()))
  )

  override def commandConfirmed[M](
      page: Page[M],
      confirmed: ConfirmedCommand
  ): Option[Out[M]] = page match
    case Page.Ledger(model) if confirmed.is(UndoLinkCommand) =>
      val links = model.links.filterNot(_ == model.undoing)
      Some((model.copy(links = links, deleting = None), PageEffect.None))
    case Page.Ledger(model) if confirmed.is(SaveEntryCommand) =>
      Some((model.copy(isEntryOpen = false), PageEffect.None))
    case Page.Ledger(model) if confirmed.is(SetLimitCommand) =>
      Some((model.copy(isLimitSet = true), PageEffect.None))
    case _ => None

  def viewPublic[M](
      page: Page[M] & PublicPage,
      appState: Unit,
      db: TypedDb[Any],
      viewer: Viewer,
      authContext: Unit
  ): Html[PageMsg] = page match
    case Page.Ledger(model) =>
      div(
        h1(text("Ledger")),
        Button(elemId = "open", onClick = Some(PageMsg.EntryToggled))(text("New entry")),
        output(id := "saves")(text(model.saves.toString)),
        div(id := "entry")(if model.isEntryOpen then entryForm(model) else Empty),
        tagForm(model),
        div(if model.isLimitSet then p(id := "limit-set")(text("Limit set")) else limitForm(model)),
        h2(id := "links-title")(text("Links")),
        ul(model.links.map(link => linkRow(link, model))*),
        h2(text("Archive")),
        input(id := "search"),
        div(
          if model.isClosed then h3(id := "closed")(text("Month closed"))
          else Button(elemId = "close", onClick = Some(PageMsg.CloseClicked))(text("Close"))
        ),
        div(model.deleting.fold(Empty)(deleteDialog(_, model)))
      )

  private def entryForm(model: LedgerModel): Html[PageMsg] =
    Html.form(id := "entry-form", onSubmit(PageMsg.SaveClicked))(
      if model.isEntryPreviewed then p(text("Preview")) else entryFields(model),
      Checkbox(
        elemId = "disabled-while-saving",
        disabled = model.entry.submitting,
        onClick = Some(PageMsg.Ignored)
      ),
      FormUi.formErrors(model.entry),
      FormUi.submitButton(model.entry, idle = "Save", busy = "Saving", elemId = "save"),
      Button(elemId = "cancel", onClick = Some(PageMsg.EntryToggled))(text("Cancel")),
      Button(elemId = "preview", onClick = Some(PageMsg.EntryPreviewToggled))(text("Preview"))
    )

  private def entryFields(model: LedgerModel): Html[PageMsg] =
    div(
      FormUi.input(model.entry, _.note, onInput = PageMsg.NoteEdited(_)),
      FormUi.fieldErrors(model.entry, _.note),
      FormUi.input(model.entry, _.amount, onInput = PageMsg.AmountEdited(_)),
      FormUi.fieldErrors(model.entry, _.amount)
    )

  private def tagForm(model: LedgerModel): Html[PageMsg] =
    Html.form(id := "tag-form", onSubmit(PageMsg.TagSubmitted))(
      FormUi.input(model.addTag, _.tag, onInput = PageMsg.TagEdited(_)),
      FormUi.fieldErrors(model.addTag, _.tag),
      FormUi.submitButton(model.addTag, idle = "Add", busy = "Adding", elemId = "add-tag")
    )

  private def limitForm(model: LedgerModel): Html[PageMsg] =
    Html.form(id := "limit-form", onSubmit(PageMsg.LimitSubmitted))(
      FormUi.number(model.setLimit, _.limit, onInput = PageMsg.LimitEdited(_)),
      FormUi.fieldErrors(model.setLimit, _.limit),
      FormUi.submitButton(model.setLimit, idle = "Set", busy = "Setting", elemId = "set-limit")
    )

  private def deleteDialog(link: String, model: LedgerModel): Html[PageMsg] =
    AlertDialog()(
      AlertDialogContent()(
        h2(text("Delete?")),
        Button(
          elemId = "confirm-delete",
          busy = model.undo.pending,
          onClick = Some(PageMsg.UndoClicked(link))
        )(text("Delete"))
      )
    )

  private def linkRow(link: String, model: LedgerModel): Html[PageMsg] =
    li(id := link)(
      span(text(link)),
      if model.approved.contains(link) then text("Approved")
      else
        Button(elemId = s"approve-$link", onClick = Some(PageMsg.ApproveClicked(link)))(
          text("Approve")
        )
      ,
      Button(
        elemId = s"undo-$link",
        busy = model.undo.pending && model.undoing == link,
        onClick = Some(PageMsg.UndoClicked(link))
      )(text("Undo")),
      Button(elemId = s"delete-$link", onClick = Some(PageMsg.DeleteClicked(link)))(
        text("Delete")
      ),
      div(
        Button(elemId = s"more-$link", onClick = Some(PageMsg.MenuToggled(link)))(text("More")),
        if model.menuOf.contains(link) then
          Popover(onClose = PageMsg.MenuToggled(link))(
            PopoverContent()(
              Button(elemId = s"mute-$link", onClick = Some(PageMsg.MenuToggled(link)))(
                text("Mute")
              )
            )
          )
        else Empty
      )
    ).setKey(link)

  def viewAuthed[M](
      page: Page[M] & AuthedPage,
      appState: Unit,
      db: TypedDb[Any],
      user: User,
      authContext: Unit
  ): Html[PageMsg] = throw MatchError(page)

  def updatePublic[M](
      page: Page[M] & PublicPage,
      appState: Unit,
      db: TypedDb[Any],
      viewer: Viewer,
      authContext: Unit,
      msg: PageMsg
  ): Out[M] = page match
    case Page.Ledger(model) =>
      msg match
        case PageMsg.EntryToggled =>
          (model.copy(isEntryOpen = !model.isEntryOpen), PageEffect.None)
        case PageMsg.EntryPreviewToggled =>
          (model.copy(isEntryPreviewed = !model.isEntryPreviewed), PageEffect.None)
        case PageMsg.NoteEdited(observation) =>
          (model.copy(entry = model.entry.setInput(_.note, observation)), PageEffect.None)
        case PageMsg.AmountEdited(observation) =>
          (model.copy(entry = model.entry.setInput(_.amount, observation)), PageEffect.None)
        case PageMsg.SaveClicked =>
          val (entry, effect) = model.entry.submit(viewer.actor, db, authContext)
          (model.copy(entry = entry, saves = model.saves + 1), effect)
        case PageMsg.TagEdited(observation) =>
          (model.copy(addTag = model.addTag.setInput(_.tag, observation)), PageEffect.None)
        case PageMsg.TagSubmitted =>
          val (addTag, effect) = model.addTag.submit(viewer.actor, db, authContext)
          (model.copy(addTag = addTag), effect)
        case PageMsg.LimitEdited(event) =>
          (model.copy(setLimit = model.setLimit.setNumberInput(_.limit, event)), PageEffect.None)
        case PageMsg.LimitSubmitted =>
          val (setLimit, effect) = model.setLimit.submit(viewer.actor, db, authContext)
          (model.copy(setLimit = setLimit), effect)
        case PageMsg.ApproveClicked(link) =>
          (model.copy(approved = model.approved + link), PageEffect.None)
        case PageMsg.MenuToggled(link) =>
          (model.copy(menuOf = Option.unless(model.menuOf.contains(link))(link)), PageEffect.None)
        case PageMsg.DeleteClicked(link) => (model.copy(deleting = Some(link)), PageEffect.None)
        case PageMsg.CloseClicked => (model.copy(isClosed = true), PageEffect.None)
        case PageMsg.UndoClicked(link) =>
          val (undo, effect) =
            model.undo.run(UndoLinkCommand(link), viewer.actor, db, authContext)
          (model.copy(undo = undo, undoing = link), effect)
        case PageMsg.Ignored => (model, PageEffect.None)

  def updateAuthed[M](
      page: Page[M] & AuthedPage,
      appState: Unit,
      db: TypedDb[Any],
      user: User,
      authContext: Unit,
      msg: PageMsg
  ): Out[M] = throw MatchError((page, msg))

  /** A refusal of `field`, or of the whole form when it is empty. */
  @JSExport
  def rejectionJson(field: String, isOutdatedPage: Boolean): String =
    val message = Message(FrameworkCopy.actionRejected)
    val error =
      if field.isEmpty then OperationError.Form("REFUSED", message)
      else OperationError.Field(field, "REFUSED", message)
    OperationRejectedResponse(List(error), isOutdatedPage).asJson.noSpaces

  @JSExport
  def ruleJson(code: String): String =
    OperationRejectedResponse(List(refusal(code))).asJson.noSpaces

  @JSExport
  def outdatedPageJson(): String =
    OperationRejectedResponse(
      List(
        OperationError.Form(FrameworkErrors.OutdatedPage, Message(FrameworkCopy.pageOutdated))
      )
    ).asJson.noSpaces
