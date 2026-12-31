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
import marcel.ui.{Button, Checkbox, FormUi, Input}
import tyrian.*
import tyrian.Html.*

import scala.scalajs.js.annotation.{JSExport, JSExportTopLevel}

/** A small ledger whose commands the driver answers. */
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

  final case class SaveEntryCommand(note: String, amount: String) derives MarcelCodec
  object SaveEntryCommand extends PublicSpec[SaveEntryCommand]

  final case class UndoLinkCommand(link: String) derives MarcelCodec
  object UndoLinkCommand extends PublicSpec[UndoLinkCommand]

  trait PublicSpec[A] extends CommandSpec[Any, Unit, A, Unit]:
    def access: AccessRule[Any, Unit, A, Unit] = AccessRule.public[Any, A]
    def validate(args: A, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: A, db: TypedDb[Any]): List[EventDraft] = Nil

  final case class LedgerModel(
      isEntryOpen: Boolean = false,
      entry: CommandFormHandle[Any, Unit, SaveEntryCommand] = SaveEntryCommand.form,
      saves: Int = 0,
      links: List[String] = List("rent", "power", "water"),
      undoing: String = "",
      undo: ActionHandle[Any, Unit, UndoLinkCommand] = UndoLinkCommand.action
  )

  enum Page[+M]:
    case Ledger(model: LedgerModel) extends Page[LedgerModel], PublicPage

  enum PageMsg:
    case EntryToggled
    case NoteEdited(observation: Input.Observation)
    case AmountEdited(observation: Input.Observation)
    case SaveClicked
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
      Some((model.copy(links = model.links.filterNot(_ == model.undoing)), PageEffect.None))
    case Page.Ledger(model) if confirmed.is(SaveEntryCommand) =>
      Some((model.copy(isEntryOpen = false), PageEffect.None))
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
        h2(id := "links-title")(text("Links")),
        ul(model.links.map(link => linkRow(link, model))*),
        h2(text("Archive")),
        input(id := "search")
      )

  private def entryForm(model: LedgerModel): Html[PageMsg] =
    Html.form(id := "entry-form", onSubmit(PageMsg.SaveClicked))(
      FormUi.input(model.entry, _.note, onInput = PageMsg.NoteEdited(_)),
      FormUi.fieldErrors(model.entry, _.note),
      FormUi.input(model.entry, _.amount, onInput = PageMsg.AmountEdited(_)),
      FormUi.fieldErrors(model.entry, _.amount),
      Checkbox(
        elemId = "disabled-while-saving",
        disabled = model.entry.submitting,
        onClick = Some(PageMsg.Ignored)
      ),
      FormUi.formErrors(model.entry),
      FormUi.submitButton(model.entry, idle = "Save", busy = "Saving", elemId = "save"),
      Button(elemId = "cancel", onClick = Some(PageMsg.EntryToggled))(text("Cancel"))
    )

  private def linkRow(link: String, model: LedgerModel): Html[PageMsg] =
    li(id := link)(
      span(text(link)),
      Button(
        elemId = s"undo-$link",
        busy = model.undo.pending && model.undoing == link,
        onClick = Some(PageMsg.UndoClicked(link))
      )(text("Undo"))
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
        case PageMsg.NoteEdited(observation) =>
          (model.copy(entry = model.entry.setInput(_.note, observation)), PageEffect.None)
        case PageMsg.AmountEdited(observation) =>
          (model.copy(entry = model.entry.setInput(_.amount, observation)), PageEffect.None)
        case PageMsg.SaveClicked =>
          val (entry, effect) = model.entry.submit(viewer.actor, db, authContext)
          (model.copy(entry = entry, saves = model.saves + 1), effect)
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
  def rejectionJson(field: String): String =
    val message = Message(FrameworkCopy.actionRejected)
    val error =
      if field.isEmpty then OperationError.Form("REFUSED", message)
      else OperationError.Field(field, "REFUSED", message)
    OperationRejectedResponse(List(error)).asJson.noSpaces
