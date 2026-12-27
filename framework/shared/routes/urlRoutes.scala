package marcel.routes

import marcel.codec.{EnumCodec, PercentEncoding}
import marcel.core.{EntityDef, RawDb, RefTo}
import marcel.macros.RoutesMacro
import marcel.policy.AuthedPage
import marcel.read.find

import scala.annotation.publicInBinary
import scala.reflect.ClassTag

/** URL codec for one path segment. Givens exist for `String`, `Int`, `Long`, `RefTo[E]` and any
  * enum with an `EnumCodec`.
  */
trait UrlArg[A]:
  def parse(segment: String): Option[A]
  def show(a: A): String

object UrlArg:
  // Browsers drop `.` and `..` segments, so a dots-only value gains two dots.
  given UrlArg[String] with
    def parse(segment: String): Option[String] =
      PercentEncoding
        .decode(segment)
        .flatMap(value =>
          if isDotsOnly(value) then Option.when(value.length > 2)(value.drop(2)) else Some(value)
        )
    def show(a: String): String = if isDotsOnly(a) then a + ".." else PercentEncoding.encode(a)

  private def isDotsOnly(value: String): Boolean = value.nonEmpty && value.forall(_ == '.')

  given UrlArg[Int] with
    def parse(segment: String): Option[Int] = segment.toIntOption
    def show(a: Int): String = a.toString

  given UrlArg[Long] with
    def parse(segment: String): Option[Long] = segment.toLongOption
    def show(a: Long): String = a.toString

  given [E]: UrlArg[RefTo[E]] with
    def parse(segment: String): Option[RefTo[E]] =
      if segment.nonEmpty then Some(RefTo[E](segment)) else None
    def show(a: RefTo[E]): String = a.value

  /** Enums round-trip by case name, spelled like a String arg (e.g. `/board/Active`). */
  given [E <: scala.reflect.Enum](using codec: EnumCodec[E]): UrlArg[E] with
    def parse(segment: String): Option[E] =
      summon[UrlArg[String]]
        .parse(segment)
        .flatMap(name => codec.decodeJson(io.circe.Json.fromString(name)).toOption)
    def show(a: E): String = summon[UrlArg[String]].show(a.toString)

/** One typed hole in a route pattern. `I` is what the page builder receives (the hydrated entity
  * for `entity[...]`, the value itself for `arg[...]`); `O` is what the extractor returns and the
  * URL carries (always the plain value / ref).
  */
private[marcel] sealed trait UrlHole[I, O]:
  /** Parse the raw segment into the extractor-side value. `None` = malformed → the route does not
    * match (the next route gets a chance).
    */
  def parseOut(segment: String): Option[O]

  /** Resolve the builder-side value. `Left(())` = the entity behind a well-formed ref is absent →
    * the route matched but is `Missing` (feeds `.onMissing`).
    */
  def resolveIn(out: O, db: RawDb): Either[Unit, I]

  /** Does the value behind `out` still exist? (Always true for plain args.) The shell re-checks
    * this on every db change so "deleted while viewing" routes to the fallback instead of rendering
    * a page whose subject is gone.
    */
  def stillPresent(out: O, db: RawDb): Boolean

  def show(out: O): String

private[marcel] final class PlainHole[A](codec: UrlArg[A]) extends UrlHole[A, A]:
  def parseOut(segment: String): Option[A] = codec.parse(segment)
  def resolveIn(out: A, db: RawDb): Either[Unit, A] = Right(out)
  def stillPresent(out: A, db: RawDb): Boolean = true
  def show(out: A): String = codec.show(out)

private[marcel] final class EntityHole[E](ed: EntityDef[E]) extends UrlHole[E, RefTo[E]]:
  def parseOut(segment: String): Option[RefTo[E]] =
    if segment.nonEmpty then Some(RefTo[E](segment)) else None
  def resolveIn(out: RefTo[E], db: RawDb): Either[Unit, E] =
    db.find(ed, out.toRef).toRight(())
  def stillPresent(out: RefTo[E], db: RawDb): Boolean =
    db.find(ed, out.toRef).isDefined
  def show(out: RefTo[E]): String = out.value

private[marcel] enum UrlSeg:
  case Lit(value: String)
  case Hole(hole: UrlHole[?, ?])

private[marcel] object UrlSeg:
  def lits(path: String): List[UrlSeg] =
    Routes.splitPath(path).map(UrlSeg.Lit(_))

/** What `arg[...]` / `entity[...]` produce; combine with `/` into patterns. */
final class HoleSpec[I, O] private[marcel] (private[marcel] val hole: UrlHole[I, O])

/** A plain typed URL param: the builder and the URL carry the same value. */
def arg[A](using codec: UrlArg[A]): HoleSpec[A, A] = new HoleSpec(new PlainHole(codec))

/** An entity URL param: the URL carries the ref, the builder receives the resolved row. A
  * well-formed ref that doesn't resolve makes the route `Missing` (→ `.onMissing` fallback or the
  * not-found page) — page code never sees an absent entity.
  */
def entity[E](using ed: EntityDef[E]): HoleSpec[E, RefTo[E]] = new HoleSpec(new EntityHole(ed))

final class Pattern1[I, O] private[marcel] (private[marcel] val segs: List[UrlSeg]):
  def /(lit: String): Pattern1[I, O] = new Pattern1(segs ++ UrlSeg.lits(lit))
  def /[I2, O2](h: HoleSpec[I2, O2]): Pattern2[I, O, I2, O2] =
    new Pattern2(segs :+ UrlSeg.Hole(h.hole))

final class Pattern2[I1, O1, I2, O2] private[marcel] (private[marcel] val segs: List[UrlSeg]):
  def /(lit: String): Pattern2[I1, O1, I2, O2] = new Pattern2(segs ++ UrlSeg.lits(lit))
  def /[I3, O3](h: HoleSpec[I3, O3]): Pattern3[I1, O1, I2, O2, I3, O3] =
    new Pattern3(segs :+ UrlSeg.Hole(h.hole))

final class Pattern3[I1, O1, I2, O2, I3, O3] private[marcel] (
    private[marcel] val segs: List[UrlSeg]
):
  def /(lit: String): Pattern3[I1, O1, I2, O2, I3, O3] = new Pattern3(segs ++ UrlSeg.lits(lit))

extension (path: String)
  /** Starts a route pattern: `"/items" / arg[RefTo[Item]]`. */
  def /[I, O](h: HoleSpec[I, O]): Pattern1[I, O] =
    new Pattern1(UrlSeg.lits(path) :+ UrlSeg.Hole(h.hole))

private[marcel] enum RouteOutcome[+Page]:
  /** Route matched and produced a page. */
  case Ok(page: Page)

  /** Route matched in shape but an entity arg didn't resolve. `fallback` is the `.onMissing` page,
    * when declared.
    */
  case Missing(fallback: Option[Page])

opaque type InternalUrl = InternalUrl.Destination

object InternalUrl:
  private[marcel] final case class Destination(path: String, pageCase: PageCase)

  @publicInBinary private[marcel] def apply(
      entry: RouteEntry[Any],
      params: List[Any]
  ): InternalUrl =
    Destination(entry.renderPath(params), PageCase(entry))

  extension (url: InternalUrl)
    private[marcel] def href: String = Routes.relativeHref(url.path)
    private[marcel] def destination: Destination = url

private[marcel] enum CaseIdentity:
  case OfClass(runtimeClass: Class[?])
  case Singleton(value: Any)

opaque type PageCase = CaseIdentity

object PageCase:
  @publicInBinary private[marcel] def apply(entry: RouteEntry[Any]): PageCase =
    entry.caseIdentity

/** Reads one URL shape's params from a path, and writes them back. */
private[marcel] final class UrlPattern(val segments: List[UrlSeg]):
  def holes: List[UrlHole[Any, Any]] =
    segments.collect { case UrlSeg.Hole(hole) => hole.asInstanceOf[UrlHole[Any, Any]] }

  /** The params of a path split by [[Routes.splitPath]]; `None` when it has another shape. */
  def parse(urlSegments: List[String]): Option[List[Any]] =
    if urlSegments.lengthCompare(segments.length) != 0 then None
    else
      segments
        .zip(urlSegments)
        .foldLeft(Option(Vector.empty[Any])) {
          case (None, _) => None
          case (Some(parsed), (UrlSeg.Lit(literal), segment)) =>
            Option.when(PercentEncoding.decode(segment).contains(literal))(parsed)
          case (Some(parsed), (UrlSeg.Hole(hole), segment)) =>
            hole.parseOut(segment).map(parsed :+ _)
        }
        .map(_.toList)

  def render(params: List[Any]): String =
    val (rendered, _) = segments.foldLeft((Vector.empty[String], params)) {
      case ((done, remaining), UrlSeg.Lit(literal)) =>
        (done :+ PercentEncoding.encode(literal), remaining)
      case ((done, param :: remaining), UrlSeg.Hole(hole)) =>
        (done :+ hole.asInstanceOf[UrlHole[Any, Any]].show(param), remaining)
      case (_, UrlSeg.Hole(_)) =>
        throw new IllegalArgumentException("fewer URL params than route holes")
    }
    if rendered.isEmpty then "/" else rendered.mkString("/", "/", "")

sealed abstract class RouteEntry[+P] private[marcel] (
    private[marcel] val pathSegments: List[UrlSeg]
):
  private val pattern = UrlPattern(pathSegments)
  protected def pageFrom(params: List[Any]): P
  protected def fallbackFrom(params: List[Any]): Option[P]

  private[marcel] def caseIdentity: CaseIdentity

  private[marcel] def paramsOf(page: Any): Option[List[Any]]

  private[marcel] final def matchSegments(
      segments: List[String]
  ): Option[RawDb => RouteOutcome[P]] =
    pattern
      .parse(segments)
      .map(params =>
        db =>
          hydrate(params, db) match
            case Some(builderArguments) => RouteOutcome.Ok(pageFrom(builderArguments))
            case None => RouteOutcome.Missing(fallbackFrom(params))
      )

  private[marcel] final def entityMiss(params: List[Any], db: RawDb): Option[Option[P]] =
    Option.unless(pattern.holes.zip(params).forall(_.stillPresent(_, db)))(fallbackFrom(params))

  private[marcel] final def renderPath(params: List[Any]): String = pattern.render(params)

  private def hydrate(params: List[Any], db: RawDb): Option[List[Any]] =
    pattern.holes
      .zip(params)
      .foldLeft(Option(Vector.empty[Any])) {
        case (None, _) => None
        case (Some(hydrated), (hole, param)) =>
          hole.resolveIn(param, db).toOption.map(hydrated :+ _)
      }
      .map(_.toList)

object Route:
  def static[C](path: String)(page: => C): Route0[C] = new Route0(UrlSeg.lits(path), () => page)

  def apply[C]: RouteFor[C] = new RouteFor[C]

final class RouteFor[C] private[marcel] ():
  def apply[I, O](pattern: Pattern1[I, O])(build: I => C)(extract: C => O)(using
      ClassTag[C]
  ): Route1[C, I, O, Nothing] =
    new Route1(pattern.segs, build, extract, None)

  def apply[I1, O1, I2, O2](pattern: Pattern2[I1, O1, I2, O2])(build: (I1, I2) => C)(
      extract: C => (O1, O2)
  )(using ClassTag[C]): Route2[C, I1, O1, I2, O2, Nothing] =
    new Route2(pattern.segs, build, extract, None)

  def apply[I1, O1, I2, O2, I3, O3](pattern: Pattern3[I1, O1, I2, O2, I3, O3])(
      build: (I1, I2, I3) => C
  )(extract: C => (O1, O2, O3))(using
      ClassTag[C]
  ): Route3[C, I1, O1, I2, O2, I3, O3, Nothing] =
    new Route3(pattern.segs, build, extract, None)

final class Route0[C] private[marcel] (routeSegments: List[UrlSeg], page: () => C)
    extends RouteEntry[C](routeSegments):
  // Singleton enum cases share the enum's class, so match them by value.
  private[marcel] lazy val caseIdentity: CaseIdentity = page().asInstanceOf[Matchable] match
    case singleton: Product if singleton.productArity == 0 => CaseIdentity.Singleton(singleton)
    case sample => CaseIdentity.OfClass(sample.getClass)

  protected def pageFrom(params: List[Any]): C = page()
  protected def fallbackFrom(params: List[Any]): Option[C] = None

  private[marcel] def paramsOf(candidate: Any): Option[List[Any]] =
    val isOwned = caseIdentity match
      case CaseIdentity.Singleton(value) => candidate == value
      case CaseIdentity.OfClass(runtimeClass) => candidate.getClass == runtimeClass
    Option.when(isOwned)(Nil)

  @publicInBinary private[marcel] def link: InternalUrl = InternalUrl(this, Nil)

sealed abstract class ParameterizedRoute[C, +P] private[marcel] (
    routeSegments: List[UrlSeg],
    paramsFrom: C => List[Any]
)(using ClassTag[C])
    extends RouteEntry[P](routeSegments):
  private[marcel] val caseIdentity: CaseIdentity =
    CaseIdentity.OfClass(summon[ClassTag[C]].runtimeClass)

  private[marcel] def paramsOf(page: Any): Option[List[Any]] = page match
    case owned: C => Some(paramsFrom(owned))
    case _ => None

final class Route1[C, I, O, +F] private[marcel] (
    routeSegments: List[UrlSeg],
    build: I => C,
    extract: C => O,
    missing: Option[O => F]
)(using ClassTag[C])
    extends ParameterizedRoute[C, C | F](routeSegments, page => List(extract(page))):
  /** The page shown when the `entity[...]` row is absent, also after it is deleted. */
  def onMissing[G](fallback: O => G): Route1[C, I, O, G] =
    new Route1(pathSegments, build, extract, Some(fallback))

  protected def pageFrom(params: List[Any]): C = build(params(0).asInstanceOf[I])
  protected def fallbackFrom(params: List[Any]): Option[F] =
    missing.map(_(params(0).asInstanceOf[O]))

  @publicInBinary private[marcel] def link: O => InternalUrl = param =>
    InternalUrl(this, List(param))

final class Route2[C, I1, O1, I2, O2, +F] private[marcel] (
    routeSegments: List[UrlSeg],
    build: (I1, I2) => C,
    extract: C => (O1, O2),
    missing: Option[(O1, O2) => F]
)(using ClassTag[C])
    extends ParameterizedRoute[C, C | F](routeSegments, extract(_).toList):
  def onMissing[G](fallback: (O1, O2) => G): Route2[C, I1, O1, I2, O2, G] =
    new Route2(pathSegments, build, extract, Some(fallback))

  protected def pageFrom(params: List[Any]): C =
    build(params(0).asInstanceOf[I1], params(1).asInstanceOf[I2])
  protected def fallbackFrom(params: List[Any]): Option[F] =
    missing.map(_(params(0).asInstanceOf[O1], params(1).asInstanceOf[O2]))

  @publicInBinary private[marcel] def link: (O1, O2) => InternalUrl =
    (first, second) => InternalUrl(this, List(first, second))

final class Route3[C, I1, O1, I2, O2, I3, O3, +F] private[marcel] (
    routeSegments: List[UrlSeg],
    build: (I1, I2, I3) => C,
    extract: C => (O1, O2, O3),
    missing: Option[(O1, O2, O3) => F]
)(using ClassTag[C])
    extends ParameterizedRoute[C, C | F](routeSegments, extract(_).toList):
  def onMissing[G](fallback: (O1, O2, O3) => G): Route3[C, I1, O1, I2, O2, I3, O3, G] =
    new Route3(pathSegments, build, extract, Some(fallback))

  protected def pageFrom(params: List[Any]): C =
    build(params(0).asInstanceOf[I1], params(1).asInstanceOf[I2], params(2).asInstanceOf[I3])
  protected def fallbackFrom(params: List[Any]): Option[F] =
    missing.map(
      _(params(0).asInstanceOf[O1], params(1).asInstanceOf[O2], params(2).asInstanceOf[O3])
    )

  @publicInBinary private[marcel] def link: (O1, O2, O3) => InternalUrl =
    (first, second, third) => InternalUrl(this, List(first, second, third))

/** Keep a table in a `val` without a type annotation: `urlFor` reads the entries from its type. */
/** A first path segment the app server owns. */
private[marcel] enum ReservedNamespace(val segment: String):
  case Marcel extends ReservedNamespace("__marcel")
  case Auth extends ReservedNamespace("auth")
  case Webhooks extends ReservedNamespace("webhooks")
  case Assets extends ReservedNamespace("assets")

private[marcel] object ReservedNamespace:
  def named(segment: String): Option[ReservedNamespace] = values.find(_.segment == segment)

private[marcel] final class RouteTableEntry[+Page] private[routes] (
    val route: RouteEntry[Page],
    val requiresLogin: Boolean
)

final class Routes[Page, Entries <: Tuple] private[marcel] (
    entries: List[RouteTableEntry[Page]],
    unmatchedHandler: Option[String => Page]
):
  /** The page for a path nothing handled; `page` gets it percent-decoded per segment. */
  def onUnmatched(page: String => Page): Routes[Page, Entries] =
    new Routes(entries, Some(page))

  /** An `InternalUrl` for a static route, else a function from its URL params to one. */
  transparent inline def urlFor[C <: Page]: Any =
    ${ RoutesMacro.urlForImpl[Page, Entries, C]('this) }

  inline def pageCase[C <: Page]: PageCase =
    ${ RoutesMacro.pageCaseImpl[Page, Entries, C]('this) }

  @publicInBinary private[marcel] def entryAt(index: Int): RouteEntry[Any] = entries(index).route

  /** Parse a page URL relative to the app's base (`"./items/abc"`; a leading `/`, the query and the
    * fragment are ignored). `Left(path)` = nothing handled the path (no route matched, or its
    * entity is missing) and no `.onUnmatched` exists.
    */
  def fromUrl(url: String, db: RawDb): Either[String, Page] =
    matchUrl(url).flatMap(_.resolve(db))

  private[marcel] def matchUrl(url: String): Either[String, MatchedRoute[Page]] =
    matchRoute(url, unmatched)

  private[marcel] def matchUrlWithRoot(
      url: String,
      rootPage: => Page
  ): Either[String, MatchedRoute[Page]] =
    matchRoute(url, path => if path == Routes.RootPath then Right(rootPage) else unmatched(path))

  /** Render the canonical URL for a page, relative to the app's base (`"./items/abc"`, `"./"` for
    * the root). Total: the macro proved every case has a route.
    */
  def toUrl(page: Page): String =
    destinationOf(page).fold(Routes.relativeHref(Routes.RootPath))(_.href)

  private[marcel] def shownUrl(page: Page, notFoundPath: Option[String]): String =
    notFoundPath.fold(toUrl(page))(Routes.relativeHref)

  /** Does any route own this page value? */
  def ownsPage(page: Page): Boolean = ownerOf(page).isDefined

  /** Re-check the current page's `entity[...]` args against the current db. `None` = all present.
    * `Some(Right(fallback))` = something vanished, navigate there. `Some(Left(path))` = something
    * vanished and no `.onMissing`/`.onUnmatched` exists → framework 404 with the page's own path.
    */
  def entityGuard(page: Page, db: RawDb): Option[Either[String, Page]] =
    ownerOf(page).flatMap((entry, params) =>
      entry
        .entityMiss(params, db)
        .map(_.toRight(entry.renderPath(params)).left.flatMap(unmatched))
    )

  private[marcel] def destinationOf(page: Page): Option[InternalUrl] =
    ownerOf(page).map(InternalUrl(_, _))

  private def matchRoute(
      url: String,
      unrouted: String => Either[String, Page]
  ): Either[String, MatchedRoute[Page]] =
    val path = Routes.pathOf(url)
    val segments = Routes.splitPath(path)
    entries.iterator
      .flatMap(entry =>
        entry.route
          .matchSegments(segments)
          .map(resolve => MatchedRoute(entry.requiresLogin, db => settle(resolve(db), path)))
      )
      .nextOption()
      .fold(
        unrouted(path).map(page => MatchedRoute(page.isInstanceOf[AuthedPage], _ => Right(page)))
      )(Right(_))

  private def settle(outcome: RouteOutcome[Page], path: String): Either[String, Page] =
    outcome match
      case RouteOutcome.Ok(page) => Right(page)
      case RouteOutcome.Missing(Some(fallback)) => Right(fallback)
      case RouteOutcome.Missing(None) => unmatched(path)

  private def unmatched(path: String): Either[String, Page] =
    unmatchedHandler.map(_(Routes.readablePath(path))).toRight(path)

  private def ownerOf(page: Page): Option[(RouteEntry[Page], List[Any])] =
    entries.iterator
      .map(_.route)
      .flatMap(route => route.paramsOf(page).map(route -> _))
      .nextOption()

object Routes:
  transparent inline def apply[Page](inline entries: RouteEntry[Page]*): Routes[Page, ?] =
    ${ RoutesMacro.applyImpl[Page]('entries) }

  @publicInBinary private[marcel] def tableEntry[Page](
      route: RouteEntry[Page],
      requiresLogin: Boolean
  ): RouteTableEntry[Page] =
    new RouteTableEntry(route, requiresLogin)

  // marcel-cli finds route tables in TASTy by this name.
  @publicInBinary private[marcel] def typed[Page, Entries <: Tuple](
      entries: RouteTableEntry[Page]*
  ): Routes[Page, Entries] =
    new Routes(entries.toList, None)

  private[marcel] def unsafe[Page](entries: Seq[RouteTableEntry[Page]]): Routes[Page, Tuple] =
    new Routes(entries.toList, None)

  /** The namespace a segment names once decoded: `%5F_marcel` names `__marcel`. */
  private[marcel] def reservedNamespaceOf(urlSegment: String): Option[ReservedNamespace] =
    PercentEncoding.decode(urlSegment).flatMap(ReservedNamespace.named)

  private[marcel] def isServerPath(pagePath: String): Boolean =
    splitPath(pagePath).headOption.flatMap(reservedNamespaceOf).isDefined

  private[marcel] val RootPath = "/"

  // The `./` keeps a first segment with `:` from reading as a URL scheme.
  private[marcel] def relativeHref(path: String): String = "./" + splitPath(path).mkString("/")

  private[marcel] def pathOf(url: String): String =
    splitPath(url.takeWhile(char => char != '?' && char != '#'))
      .filterNot(_ == ".")
      .mkString(RootPath, "/", "")

  /** `path` with each segment percent-decoded, or kept as is when its escapes are malformed. */
  private[marcel] def readablePath(path: String): String =
    path
      .split("/", -1)
      .map(segment => PercentEncoding.decode(segment).getOrElse(segment))
      .mkString("/")

  private[marcel] def splitPath(path: String): List[String] =
    path.split('/').toList.filter(_.nonEmpty)
