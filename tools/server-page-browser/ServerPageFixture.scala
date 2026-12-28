package marcel.shell

import io.circe.{Decoder, Encoder}
import io.circe.syntax.*
import marcel.codec.MarcelCodec
import marcel.core.*
import marcel.entity.*
import marcel.i18n.Messages
import marcel.interop.{ImperativeWidget, Widget}
import marcel.page.*
import marcel.policy.*
import marcel.read.*
import marcel.routes.*
import marcel.rules.*
import marcel.runtime.ClientSlices
import marcel.sync.{ClientSync, SyncIdentity}
import tyrian.*
import tyrian.Html.*

import java.time.Instant
import scala.scalajs.js
import scala.scalajs.js.annotation.{JSExport, JSExportTopLevel}

@unbounded
final case class Dish(
    id: RefTo[Dish],
    createdAt: Instant,
    updatedAt: Instant,
    name: String
) extends Entity[Dish] derives MarcelCodec, MarcelEntity

final case class BellProps(sound: String) derives MarcelCodec

enum BellEvent derives MarcelCodec:
  case Rang(sound: String)

final class BellWidget extends ImperativeWidget[BellProps, BellEvent]:
  def mount(props: BellProps): Unit = emit(BellEvent.Rang(props.sound))
  def propsChanged(props: BellProps): Unit = ()
  def unmount(): Unit = ()

object Bell extends Widget[BellWidget]

final case class PopularQuery(count: Int) derives MarcelCodec

object PopularQuery extends LiveQuerySpec[Any, Unit, PopularQuery, Unit, List[String]]:
  def access: AccessRule[Any, Unit, PopularQuery, Unit] = AccessRule.public[Any, PopularQuery]

/** An app whose public page the driver shows as the server would send it. */
@JSExportTopLevel("ServerPageFixture")
object ServerPageFixture
    extends MarcelTyrianApp[
      ServerPageFixture.Page,
      ServerPageFixture.PageMsg,
      Unit,
      Nothing,
      Any,
      Unit
    ](using
      new SchemaEntities[Any](List(summon[EntityDef[Dish]])),
      Decoder[Unit],
      Encoder[Unit]
    ):

  final case class OrderModel(
      name: String = "",
      story: String = "\nOnce <b>",
      note: String = "",
      isSubscribed: Boolean = false,
      plan: String = "free",
      size: String = "small",
      toppings: Set[String] = Set("salt"),
      clicks: Int = 0,
      rings: List[String] = Nil,
      heard: List[String] = Nil
  )

  enum Page[+M]:
    case Order(model: OrderModel) extends Page[OrderModel], PublicPage

  enum PageMsg:
    case NameTyped(name: String)
    case StoryTyped(story: String)
    case Subscribed
    case PlanChosen(plan: String)
    case SizeChosen(size: String)
    case ToppingsChosen(toppings: Set[String])
    case Noted(note: String)
    case Heard(change: String)
    case Clicked
    case Rang(event: BellEvent)

  type Out[M] = (M, PageEffect[PageMsg, Any, Unit])

  private val dishDef = summon[EntityDef[Dish]]
  private val dish = RefTo[Dish]("soup")

  val initialPage: Page[Any] = Page.Order(OrderModel())
  val initialAppState: Unit = ()
  val readPolicy: ReadPolicy.Aux[Any, Unit] = ReadPolicy.unsafeUnfiltered
  val invariants: InvariantSet = InvariantSet.empty
  val pageTiers: PageTiers[Page[Any]] = PageTiers.unsafe[Page[Any]]()
  val handleLifecycle: HandleScan[Page[Any]] = HandleScan.derived
  final val routes = Routes[Page[Any]](
    Route.static[Page.Order]("/page.html")(Page.Order(OrderModel()))
  )

  def viewPublic[M](
      page: Page[M] & PublicPage,
      appState: Unit,
      db: TypedDb[Any],
      viewer: Viewer,
      authContext: Unit
  ): Html[PageMsg] = page match
    case Page.Order(model) =>
      Tag(
        "article",
        Nil,
        List(
          Empty,
          p(_class := "greeting")(text("Hello, "), text(""), text("<Ana> & co")),
          p(id := "dish")(
            text(
              PartialEntityView(db, dishDef).find(dish).fold("loading")(_.name, "no such dish")
            )
          ),
          p(id := "popular")(
            text(PopularQuery.watch(PopularQuery(2)).fold("loading")(_.mkString(", ")))
          ),
          div(id := "raw")().innerHtml("<em>raw</em>"),
          Bell(BellProps("ding"))(PageMsg.Rang(_)),
          details(id := "opened", attribute("open", ""))(summary("One"), text("1")),
          details(id := "closed")(summary("Two"), text("2")),
          input(id := "name", value := model.name, onInput(PageMsg.NameTyped(_))),
          textarea(id := "story", value := model.story, onInput(PageMsg.StoryTyped(_)))(),
          input(
            id := "subscribed",
            _type := "checkbox",
            checked(model.isSubscribed),
            onChange(_ => PageMsg.Subscribed)
          ),
          select(id := "plan", onChange(PageMsg.PlanChosen(_)))(
            option(value := "free", selected(model.plan == "free"))(text("Free")),
            option(value := "paid", selected(model.plan == "paid"))(text("Paid"))
          ),
          toppingsSelect(model),
          input(
            id := "spice",
            _type := "range",
            onInput(spice => PageMsg.Heard(s"spice $spice"))
          ),
          select(
            id := "side",
            attribute("size", "3"),
            onChange(side => PageMsg.Heard(s"side $side"))
          )(option(value := "rice")(text("Rice")), option(value := "beans")(text("Beans"))),
          input(id := "note", value := model.note, onChange(PageMsg.Noted(_))),
          textarea(id := "draft")(text("draft")),
          pre(id := "recipe")(text("\nOne")),
          output(id := "heard")(text(model.heard.mkString("|"))),
          sizeRadio("large", model),
          sizeRadio("small", model),
          button(id := "click", onClick(PageMsg.Clicked))(text("Click")),
          output(id := "model")(
            text(
              List(
                model.name,
                model.story,
                model.isSubscribed,
                model.plan,
                model.size,
                model.toppings.toList.sorted.mkString("+"),
                model.clicks,
                model.rings.mkString
              ).mkString("|")
            )
          )
        )
      )

  private def toppingsSelect(model: OrderModel): Html[PageMsg] =
    def chosen(event: Tyrian.Event): Set[String] =
      val options = event.target.asInstanceOf[js.Dynamic].selectedOptions
      js.Array.from(options.asInstanceOf[js.Iterable[js.Dynamic]]).map(_.value.toString).toSet
    select(
      id := "toppings",
      attribute("multiple", ""),
      onEvent("change", event => PageMsg.ToppingsChosen(chosen(event)))
    )(
      List("salt", "basil", "chili").map(topping =>
        option(value := topping, selected(model.toppings(topping)))(text(topping))
      )
    )

  private def sizeRadio(size: String, model: OrderModel): Html[PageMsg] =
    input(
      id := size,
      _type := "radio",
      name := "size",
      checked(model.size == size),
      onChange(_ => PageMsg.SizeChosen(size))
    )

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
    case Page.Order(model) =>
      val next = msg match
        case PageMsg.NameTyped(name) => model.copy(name = name)
        case PageMsg.StoryTyped(story) => model.copy(story = story)
        case PageMsg.Subscribed => model.copy(isSubscribed = !model.isSubscribed)
        case PageMsg.PlanChosen(plan) => model.copy(plan = plan)
        case PageMsg.SizeChosen(size) => model.copy(size = size)
        case PageMsg.ToppingsChosen(toppings) => model.copy(toppings = toppings)
        case PageMsg.Noted(note) => model.copy(note = note, heard = model.heard :+ s"note $note")
        case PageMsg.Heard(change) => model.copy(heard = model.heard :+ change)
        case PageMsg.Clicked => model.copy(clicks = model.clicks + 1)
        case PageMsg.Rang(BellEvent.Rang(sound)) => model.copy(rings = sound :: model.rings)
      (next, PageEffect.None)

  def updateAuthed[M](
      page: Page[M] & AuthedPage,
      appState: Unit,
      db: TypedDb[Any],
      user: User,
      authContext: Unit,
      msg: PageMsg
  ): Out[M] = throw MatchError((page, msg))

  private val rows: RawDb =
    val soup = Dish(dish, Instant.EPOCH, Instant.EPOCH, "Soup")
    Map(dishDef.name -> Map(dish.toRef -> soup.asJson.asObject.get.toMap))

  @JSExport
  def rowsJson(): String = rows.asJson.noSpaces

  private val popular = List("Soup", "Bread").asJson

  @JSExport
  def liveResultsJson(): String =
    LiveQueryResults(
      Map(PopularQuery.key(PopularQuery(2)) -> LiveQueryOutcome.Ready(popular))
    ).asJson.noSpaces

  @JSExport
  def serverHtml(): String =
    // On the server every slice is covered.
    ClientSlices.sync(
      ClientSync.State.empty[Unit](SyncIdentity.of(None)),
      CoverState(Set(CoveringKey.Row(dishDef.name, dish.toRef)))
    )
    val readable = readPolicy.viewerRows(
      None,
      TypedDb.detached[Any](rows),
      Map(dishDef.name -> dishDef)
    )
    publicPageHtml("/page.html", readable.settled, _ => Some(popular), Messages.source)
      .getOrElse(throw IllegalStateException("the fixture's page was not written"))
