package marcel.auth

import marcel.routes.{NativePage, Routes}
import marcel.i18n.{CopyCatalog, CopyEntry, FrameworkCopy, Message, Messages}

import java.util.regex.Matcher
import scala.util.matching.Regex

/** Where a `{{copy:...}}` reference sits, which decides how the translation must be escaped before
  * it is spliced in. A translation is DATA (an app's catalog, ultimately a person's typing): an
  * apostrophe in "Você não está logado" must not close a JavaScript string literal, and a `<b>` in
  * a translation must not become markup.
  */
enum PageTextContext:
  case Html
  case JavaScript

/** A bundled auth resource, its route, and the app file that may shadow it. */
private[marcel] enum AuthPageAsset(
    val requestPath: String,
    val overrideFileName: String,
    val resourcePath: String,
    val context: PageTextContext
):
  case LoginPage
      extends AuthPageAsset(
        "/auth/login",
        "auth-login.html",
        "/marcel-auth/login.html",
        PageTextContext.Html
      )
  case RegisterPage
      extends AuthPageAsset(
        "/auth/register",
        "auth-register.html",
        "/marcel-auth/register.html",
        PageTextContext.Html
      )
  case OAuthFinishPage
      extends AuthPageAsset(
        "/auth/oauth/finish",
        "auth-oauth-finish.html",
        "/marcel-auth/oauth-finish.html",
        PageTextContext.Html
      )
  case ForgotPasswordPage
      extends AuthPageAsset(
        "/auth/forgot-password",
        "auth-forgot-password.html",
        "/marcel-auth/forgot-password.html",
        PageTextContext.Html
      )
  case ResetPasswordPage
      extends AuthPageAsset(
        "/auth/reset-password",
        "auth-reset-password.html",
        "/marcel-auth/reset-password.html",
        PageTextContext.Html
      )
  case AcceptInvitationPage
      extends AuthPageAsset(
        "/auth/accept-invitation",
        "auth-accept-invitation.html",
        "/marcel-auth/accept-invitation.html",
        PageTextContext.Html
      )
  case AccessStatusPage
      extends AuthPageAsset(
        "/auth/access-status",
        "auth-access-status.html",
        "/marcel-auth/access-status.html",
        PageTextContext.Html
      )
  case PeoplePage
      extends AuthPageAsset(
        "/" + NativePage.People.path,
        "auth-people.html",
        "/marcel-auth/people.html",
        PageTextContext.Html
      )
  case LoginScript
      extends AuthPageAsset(
        "/__marcel/auth/login.js",
        "auth-login.js",
        "/marcel-auth/login.js",
        PageTextContext.JavaScript
      )
  case RegisterScript
      extends AuthPageAsset(
        "/__marcel/auth/register.js",
        "auth-register.js",
        "/marcel-auth/register.js",
        PageTextContext.JavaScript
      )
  case OAuthFinishScript
      extends AuthPageAsset(
        "/__marcel/auth/oauth/finish.js",
        "auth-oauth-finish.js",
        "/marcel-auth/oauth-finish.js",
        PageTextContext.JavaScript
      )
  case ForgotPasswordScript
      extends AuthPageAsset(
        "/__marcel/auth/forgot-password.js",
        "auth-forgot-password.js",
        "/marcel-auth/forgot-password.js",
        PageTextContext.JavaScript
      )
  case ResetPasswordScript
      extends AuthPageAsset(
        "/__marcel/auth/reset-password.js",
        "auth-reset-password.js",
        "/marcel-auth/reset-password.js",
        PageTextContext.JavaScript
      )
  case AcceptInvitationScript
      extends AuthPageAsset(
        "/__marcel/auth/accept-invitation.js",
        "auth-accept-invitation.js",
        "/marcel-auth/accept-invitation.js",
        PageTextContext.JavaScript
      )
  case AccessStatusScript
      extends AuthPageAsset(
        "/__marcel/auth/access-status.js",
        "auth-access-status.js",
        "/marcel-auth/access-status.js",
        PageTextContext.JavaScript
      )
  case PeopleScript
      extends AuthPageAsset(
        "/__marcel/auth/people.js",
        "auth-people.js",
        "/marcel-auth/people.js",
        PageTextContext.JavaScript
      )
  case LandingScript
      extends AuthPageAsset(
        "/__marcel/auth/landing.js",
        "auth-landing.js",
        "/marcel-auth/landing.js",
        PageTextContext.JavaScript
      )

/** Why an auth page could not be served as written. */
enum AuthPageTextError:
  /** The page names a definition no manifest has. A typo in the file, or a definition that was
    * renamed or removed from `Copy` while the page kept referring to it.
    */
  case UnknownReferences(ids: List[String])

  def render: String = this match
    case UnknownReferences(ids) =>
      s"unknown copy reference(s): ${ids.mkString(", ")}"

/** In a `.js` asset, each `{{copy:...}}` must sit inside a string literal. */
object AuthPageText:

  private enum CopyNamespace(val wire: String):
    case Framework extends CopyNamespace("framework")
    case App extends CopyNamespace("app")

  private final case class CopyReference(namespace: CopyNamespace, id: String):
    def render: String = s"${namespace.wire}.$id"

  /** `{{copy:<namespace>.<fieldId>}}`, where the namespace is `framework` or `app`. */
  private val Reference = """\{\{copy:(framework|app)\.([A-Za-z][A-Za-z0-9_]*)\}\}""".r

  private val SourceLangAttribute = "<html lang=\"en\">"

  /** Uses serve-time parsing and resolution. Plurals and enums are unknown because assets splice
    * only text definitions.
    */
  private[marcel] def unknownAppReferences(body: String, appCopy: CopyCatalog): List[String] =
    unknownReferences(body, appCopy)
      .filter(_.namespace == CopyNamespace.App)
      .map(_.render)

  /** Substitutes copy references, `{{appName}}` and `{{signedInPath}}`, the app page after sign-in
    * relative to the app root (empty for the root itself), escaped for the asset context. Unknown
    * copy references fail; unnamed runtimes use the translated sign-in label. In scripts, the last
    * two must be inside a string literal.
    */
  def substitute(
      body: String,
      messages: Messages,
      context: PageTextContext,
      appName: Option[String] = None,
      signedInPath: String = Routes.RootPath
  ): Either[AuthPageTextError, String] =
    val unknown = unknownReferences(body, messages.sourceCopy).map(_.render)
    if unknown.nonEmpty then Left(AuthPageTextError.UnknownReferences(unknown))
    else
      val name = appName.getOrElse(messages.render(Message(FrameworkCopy.signIn)))
      def escaped(value: String): String = context match
        case PageTextContext.Html => escapeHtml(value)
        case PageTextContext.JavaScript => escapeJs(value)
      Right(
        substituteKnownReferences(body, messages, context)
          .replace("{{appName}}", escaped(name))
          .replace("{{signedInPath}}", escaped(signedInPath.stripPrefix("/")))
      )

  private def unknownReferences(body: String, appCopy: CopyCatalog): List[CopyReference] =
    references(body)
      .filter(reference => template(reference, appCopy).isEmpty)
      .toList
      .distinct
      .sortBy(_.render)

  private def references(body: String): Iterator[CopyReference] =
    Reference.findAllMatchIn(body).map(referenceOf)

  private def referenceOf(matched: Regex.Match): CopyReference =
    val namespace =
      if matched.group(1) == CopyNamespace.App.wire then CopyNamespace.App
      else CopyNamespace.Framework
    CopyReference(namespace, matched.group(2))

  private def substituteKnownReferences(
      body: String,
      messages: Messages,
      context: PageTextContext
  ): String =
    val translated = Reference.replaceAllIn(
      body,
      matched =>
        val reference = referenceOf(matched)
        template(reference, messages.sourceCopy) match
          case None => Matcher.quoteReplacement(matched.matched)
          case Some(entry) =>
            // The source comes from a manifest, not from the file, so it is rendered through the
            // catalog exactly like any other message.
            val rendered = messages.render(entry)
            Matcher.quoteReplacement(context match
              case PageTextContext.Html => escapeHtml(rendered)
              case PageTextContext.JavaScript => escapeJs(rendered))
    )
    translated.replace(SourceLangAttribute, s"<html lang=\"${messages.locale.tag}\">")

  /** Only TEXT definitions can be spliced into a page: a plural needs a count the page does not
    * have, and an enum section is not a sentence.
    */
  private def template(
      reference: CopyReference,
      appCopy: CopyCatalog
  ): Option[CopyEntry.Text] =
    val catalog = reference.namespace match
      case CopyNamespace.App => appCopy
      case CopyNamespace.Framework => FrameworkCopy.definitions
    catalog.byId(reference.id).collect { case text: CopyEntry.Text => text }

  /** The file extension decides the context: an auth page is `.html`, its script is `.js`. */
  def contextOf(fileName: String): PageTextContext =
    if fileName.endsWith(".js") then PageTextContext.JavaScript else PageTextContext.Html

  /** Escapes text content AND attribute values in one pass — quotes included — so the same
    * substitution is safe wherever the reference sits in the document.
    */
  private def escapeHtml(value: String): String =
    value.iterator.map {
      case '&' => "&amp;"
      case '<' => "&lt;"
      case '>' => "&gt;"
      case '"' => "&quot;"
      case '\'' => "&#39;"
      case other => other.toString
    }.mkString

  /** Escapes for the inside of a JavaScript string literal of ANY flavour: both quote characters
    * and the backtick, plus `${` so a template literal cannot start an interpolation.
    *
    * `</` becomes `<\/` because an inline `<script>` block ends at the first literal `</script>` —
    * a translation containing one would otherwise close the block and turn the rest into markup.
    * (`\/` is just `/` to a JavaScript parser.)
    */
  private def escapeJs(value: String): String =
    val escaped = value.iterator.map {
      case '\\' => "\\\\"
      case '\'' => "\\'"
      case '"' => "\\\""
      case '`' => "\\`"
      case '\n' => "\\n"
      case '\r' => "\\r"
      case '\u2028' => "\\u2028"
      case '\u2029' => "\\u2029"
      case other => other.toString
    }.mkString
    escaped.replace("${", "\\${").replace("</", "<\\/")
