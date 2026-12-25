package marcel.cli.inspection.rules

import marcel.cli.report.*
import marcel.cli.workspace.*

enum FrontendSource:
  case Page, EscapeHatch, Outside

enum AttributeNameForm:
  case ByName, ByPairs, BySpec

enum PairForm:
  case Arrow, Tuple

enum FrontendBoundaryViolation(val code: InspectionCode, val hint: String):
  case BrowserAccessInPage
      extends FrontendBoundaryViolation(
        InspectionCode.FrontendBoundaryViolation,
        "Browser APIs belong inside a custom imperative widget (js/widgets/) or a port (js/ports/) — never in page code, and never in a public member of a hatch data type that page code can name."
      )

  case PublicHatchMember
      extends FrontendBoundaryViolation(
        InspectionCode.FrontendHatchPublicMember,
        "A widget companion or port object exposes only the channels its framework base defines; make the member private or protected."
      )

  case HatchLeak
      extends FrontendBoundaryViolation(
        InspectionCode.FrontendHatchLeak,
        "From js/widgets/ and js/ports/ a page may name only a widget's or port's channels and the data types declared there."
      )

  case StringUrlInPage
      extends FrontendBoundaryViolation(
        InspectionCode.FrontendStringUrl,
        "Link with Link(target) and send the browser there from update with PageEffect.Navigate(target), where target is a page of this app as AppRoutes.table.urlFor[Page.X](...), another site as UrlString(\"https://...\") (UrlString.parse for a URL known only at runtime), a framework page as NativePage.Login, or a stored file as its StoredFileRef entity field. Mark the current page's link with NavLink(AppRoutes.table.urlFor[Page.X](...), currentUrl)(...). Link to an Email or a PhoneNumber with Link(email) or Link(phone), and offer a file the page builds with Link(DownloadFile(...)). A string URL is never checked against the route table."
      )

object FrontendBoundary:
  val EscapeHatchDirectories: List[String] =
    List(SourceRoot.Js.subdirectory("widgets"), SourceRoot.Js.subdirectory("ports"))

  private val ForbiddenRoots = List("org.scalajs.dom", "scala.scalajs.js")
  private val AllowedRoots = List("scala.scalajs.js.annotation")
  private val HrefAttribute = "tyrian.HtmlAttributes.href"
  private val StringNavigations = Set("tyrian.Nav.pushUrl", "tyrian.Nav.loadUrl")
  private val AttributeNameFormsByBuilder: Map[String, AttributeNameForm] =
    List(
      "tyrian.AttributeSyntax.attribute",
      "tyrian.AttributeSyntax.attr",
      "tyrian.AttributeSyntax.property",
      "tyrian.AttributeSyntax.prop",
      "tyrian.Attribute.apply",
      "tyrian.Attribute.<init>",
      "tyrian.Property.apply",
      "tyrian.PropertyString.apply",
      "tyrian.PropertyString.<init>",
      "tyrian.AttributeName.<init>",
      "tyrian.AttributeNameString.<init>",
      "tyrian.PropertyName.<init>",
      "tyrian.PropertyNameString.<init>"
    ).map(_ -> AttributeNameForm.ByName).toMap ++
      List("tyrian.AttributeSyntax.attributes", "tyrian.AttributeSyntax.properties")
        .map(_ -> AttributeNameForm.ByPairs) ++
      List("tyrian.Attribute.fromString", "tyrian.Property.fromString")
        .map(_ -> AttributeNameForm.BySpec)
  private val PairFormsByConstructor: Map[String, PairForm] = Map(
    "scala.Predef.ArrowAssoc.->" -> PairForm.Arrow,
    "scala.Tuple2.apply" -> PairForm.Tuple,
    "scala.Tuple2.<init>" -> PairForm.Tuple
  )

  def classify(relativePath: String): FrontendSource =
    if EscapeHatchDirectories.exists(relativePath.startsWith) then FrontendSource.EscapeHatch
    else if SourceRoot.Js.containsFile(relativePath) then FrontendSource.Page
    else FrontendSource.Outside

  def isEscapeHatchSource(relativePath: String): Boolean =
    classify(relativePath) == FrontendSource.EscapeHatch

  def isForbiddenSymbol(fullName: String): Boolean =
    val normalized = normalize(fullName)
    ForbiddenRoots.exists(root => isUnder(normalized, root)) &&
    !AllowedRoots.exists(root => isUnder(normalized, root))

  def isHrefAttribute(fullName: String): Boolean = normalize(fullName) == HrefAttribute

  def isStringNavigation(fullName: String): Boolean =
    StringNavigations.contains(normalize(fullName))

  def attributeNameFormOf(fullName: String): Option[AttributeNameForm] =
    AttributeNameFormsByBuilder.get(normalize(fullName))

  def pairFormOf(fullName: String): Option[PairForm] =
    PairFormsByConstructor.get(normalize(fullName))

  def isHrefName(attributeName: String): Boolean = attributeName.equalsIgnoreCase("href")

  def isHrefSpec(spec: String): Boolean = spec.split("=").toList match
    case name :: _ :: _ => isHrefName(name)
    case _ => false

  def normalize(fullName: String): String = fullName.replace("$.", ".").stripSuffix("$")

  private def isUnder(fullName: String, root: String): Boolean =
    fullName == root || fullName.startsWith(root + ".")
