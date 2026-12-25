package marcel.test

import marcel.auth.{AuthPageAsset, AuthPageText, AuthPageTextError, PageTextContext}
import marcel.i18n.*
import munit.FunSuite

import java.nio.charset.StandardCharsets

/** The bundled auth pages are the one user-visible surface the Tyrian shell does not render, so
  * their copy is written as `{{copy:framework.<id>}}` references resolved at serve time. This pins
  * both halves: the substitution itself, and the fact that every reference in the shipped resources
  * names a definition the framework manifest actually has and the catalog actually translates.
  */
class AuthPagesI18nSpec extends FunSuite:

  private val HtmlResources = List(
    "marcel-auth/login.html",
    "marcel-auth/register.html",
    "marcel-auth/oauth-finish.html",
    "marcel-auth/forgot-password.html",
    "marcel-auth/reset-password.html",
    "marcel-auth/accept-invitation.html",
    "marcel-auth/access-status.html",
    "marcel-auth/people.html"
  )

  private val ScriptResources = List(
    "marcel-auth/login.js",
    "marcel-auth/register.js",
    "marcel-auth/oauth-finish.js",
    "marcel-auth/forgot-password.js",
    "marcel-auth/reset-password.js",
    "marcel-auth/accept-invitation.js",
    "marcel-auth/access-status.js",
    "marcel-auth/people.js",
    "marcel-auth/landing.js"
  )

  private val PageResources = HtmlResources ::: ScriptResources

  private def resource(path: String): String =
    val stream = Option(getClass.getClassLoader.getResourceAsStream(path))
      .getOrElse(fail(s"missing resource: $path"))
    try new String(stream.readAllBytes(), StandardCharsets.UTF_8)
    finally stream.close()

  private val referencePattern = """\{\{copy:(framework|app)\.([A-Za-z][A-Za-z0-9_]*)\}\}""".r

  private val ptBrCatalog: Catalog = FrameworkCatalog.ptBrCatalog

  private val ptBr: Messages = FrameworkCatalog.ptBr

  private def referenceIds(paths: List[String]): List[(String, String)] =
    paths
      .flatMap(path =>
        referencePattern.findAllMatchIn(resource(path)).map(m => m.group(1) -> m.group(2))
      )
      .distinct

  /** A one-key catalog whose translation carries every character the two escapers must neutralise:
    * markup, both quotes, an ampersand, a backslash, a template-literal interpolation and a
    * `</script>` end tag.
    */
  private val hostileTranslation =
    """<b>Entre</b> & "aqui" 'agora' \ ${x} </script>"""

  private val hostile: Messages =
    Messages.of(
      Locale.PtBr,
      Catalog(Locale.PtBr, Map("Sign in" -> CatalogEntry.Text(hostileTranslation)), Map.empty)
    )

  private def rendered(body: String, messages: Messages, context: PageTextContext): String =
    AuthPageText.substitute(body, messages, context) match
      case Right(value) => value
      case Left(failure) => fail(failure.render)

  /** An app manifest, for the `app.` namespace an app-shadowed page may use. */
  private val appWelcomeBack = "Welcome back"

  private val appCopy: CopyCatalog =
    CopyCatalog.of(List(CopyEntry.Text("welcomeBack", appWelcomeBack, None, Nil))) match
      case Right(value) => value
      case Left(problems) => fail(problems.map(_.render).mkString("; "))

  test("the auth asset inventory names every file the routes allow an app to shadow"):
    assertEquals(
      AuthPageAsset.values.toList.map(_.overrideFileName),
      List(
        "auth-login.html",
        "auth-register.html",
        "auth-oauth-finish.html",
        "auth-forgot-password.html",
        "auth-reset-password.html",
        "auth-accept-invitation.html",
        "auth-access-status.html",
        "auth-people.html",
        "auth-login.js",
        "auth-register.js",
        "auth-oauth-finish.js",
        "auth-forgot-password.js",
        "auth-reset-password.js",
        "auth-accept-invitation.js",
        "auth-access-status.js",
        "auth-people.js",
        "auth-landing.js"
      )
    )

  test("app reference validation accepts only registered text definitions"):
    val plural = CopyEntry.Plural("bookingCount", "{n} booking", "{n} bookings", None, Nil)
    val enumEntry = CopyEntry.Enum(
      "status",
      marcel.core.EnumName("Status"),
      List(EnumCaseCopy("Open", "Open"))
    )
    val definitions = CopyCatalog
      .of(appCopy.entries ++ List(plural, enumEntry))
      .fold(problems => fail(problems.map(_.render).mkString("; ")), identity)
    assertEquals(
      AuthPageText.unknownAppReferences(
        "{{copy:app.welcomeBack}} {{copy:app.bookingCount}} {{copy:app.status}} " +
          "{{copy:app.nope}} {{copy:app.nope}} {{copy:framework.nope}}",
        definitions
      ),
      List("app.bookingCount", "app.nope", "app.status")
    )

  private val withApp: Messages =
    Messages.of(
      Locale.PtBr,
      Catalog(
        Locale.PtBr,
        Map(appWelcomeBack -> CatalogEntry.Text("Bem-vindo de volta")),
        Map.empty
      ),
      appCopy
    )

  test("a reference is replaced by the translation of the definition it names"):
    assertEquals(
      rendered("<h1>{{copy:framework.signIn}}</h1>", ptBr, PageTextContext.Html),
      "<h1>Entrar</h1>"
    )

  test("several references on one line are all replaced"):
    assertEquals(
      rendered(
        "{{copy:framework.noAccountYet}} {{copy:framework.createOne}}",
        ptBr,
        PageTextContext.Html
      ),
      "Ainda não tem conta? Criar uma"
    )

  test("a definition the catalog does not translate degrades to its English source"):
    val untranslated = Messages.of(Locale.PtBr, Catalog.empty(Locale.PtBr))
    assertEquals(
      rendered("{{copy:framework.signIn}}", untranslated, PageTextContext.Html),
      "Sign in"
    )

  test("an unknown id is a typed failure, and the page is not served half-resolved"):
    assertEquals(
      AuthPageText.substitute("{{copy:framework.nope}}", ptBr, PageTextContext.Html),
      Left(AuthPageTextError.UnknownReferences(List("framework.nope")))
    )

  test("a framework id is not reachable through the app namespace, and the reverse"):
    assertEquals(
      AuthPageText.substitute("{{copy:app.signIn}}", ptBr, PageTextContext.Html),
      Left(AuthPageTextError.UnknownReferences(List("app.signIn")))
    )
    assertEquals(
      AuthPageText.substitute("{{copy:framework.welcomeBack}}", withApp, PageTextContext.Html),
      Left(AuthPageTextError.UnknownReferences(List("framework.welcomeBack")))
    )

  test("an app-shadowed page resolves its own definitions through the app namespace"):
    assertEquals(
      rendered("<p>{{copy:app.welcomeBack}}</p>", withApp, PageTextContext.Html),
      "<p>Bem-vindo de volta</p>"
    )

  test("every unknown id in one page is reported, not just the first"):
    assertEquals(
      AuthPageText.substitute(
        "{{copy:framework.nope}} {{copy:app.alsoNope}}",
        ptBr,
        PageTextContext.Html
      ),
      Left(AuthPageTextError.UnknownReferences(List("app.alsoNope", "framework.nope")))
    )

  test("a definition's argument placeholder survives for the page script to substitute"):
    // This boundary retrieves a TEMPLATE, not a finished message: `{provider}` is the page's to
    // fill, and swallowing it here is how the marker used to reach the browser.
    assertEquals(
      rendered("'{{copy:framework.continueWithProvider}}'", ptBr, PageTextContext.JavaScript),
      "'Continuar com {provider}'"
    )
    assertEquals(
      rendered(
        "{{copy:framework.continueWithProvider}}",
        Messages.source,
        PageTextContext.JavaScript
      ),
      "Continue with {provider}"
    )

  test("text outside a reference is untouched"):
    val body = "const label = '{{copy:framework.or}}'; // a {literal} brace stays"
    assertEquals(
      rendered(body, ptBr, PageTextContext.JavaScript),
      "const label = 'ou'; // a {literal} brace stays"
    )

  test("the document language becomes the rendered locale"):
    assertEquals(
      rendered("<html lang=\"en\">", ptBr, PageTextContext.Html),
      "<html lang=\"pt-BR\">"
    )

  test("the source renderer leaves the page in English, lang included"):
    assertEquals(
      rendered(
        "<html lang=\"en\"><h1>{{copy:framework.signIn}}</h1>",
        Messages.source,
        PageTextContext.Html
      ),
      "<html lang=\"en\"><h1>Sign in</h1>"
    )

  test("the served file's extension picks the escaping context"):
    assertEquals(AuthPageText.contextOf("auth-login.html"), PageTextContext.Html)
    assertEquals(AuthPageText.contextOf("auth-login.js"), PageTextContext.JavaScript)

  test("an HTML page escapes markup, quotes and ampersands in the translation"):
    assertEquals(
      rendered("<h1>{{copy:framework.signIn}}</h1>", hostile, PageTextContext.Html),
      "<h1>&lt;b&gt;Entre&lt;/b&gt; &amp; &quot;aqui&quot; &#39;agora&#39; \\ ${x} " +
        "&lt;/script&gt;</h1>"
    )

  test("an HTML attribute value cannot be closed by a translation"):
    assertEquals(
      rendered(
        """<input placeholder="{{copy:framework.signIn}}">""",
        hostile,
        PageTextContext.Html
      ),
      """<input placeholder="&lt;b&gt;Entre&lt;/b&gt; &amp; &quot;aqui&quot; &#39;agora&#39; """ +
        """\ ${x} &lt;/script&gt;">"""
    )

  test("a script escapes both quotes, the backslash and the template interpolation"):
    assertEquals(
      rendered("const label = '{{copy:framework.signIn}}';", hostile, PageTextContext.JavaScript),
      """const label = '<b>Entre<\/b> & \"aqui\" \'agora\' \\ \${x} <\/script>';"""
    )

  test("a translation inside a template literal cannot start an interpolation or close it"):
    val body = rendered("fail(`{{copy:framework.signIn}}`);", hostile, PageTextContext.JavaScript)
    val unescapedInterpolation = """(?<!\\)\$\{""".r
    assert(unescapedInterpolation.findFirstIn(body).isEmpty, body)
    assert(body.contains("""\${x}"""), body)
    // Exactly two backticks left: the literal's own delimiters.
    assertEquals(body.count(_ == '`'), 2, body)

  test("a translation cannot break out of an inline script with </script>"):
    val body =
      rendered("const label = '{{copy:framework.signIn}}';", hostile, PageTextContext.JavaScript)
    assert(!body.contains("</script>"), body)
    assert(body.contains("""<\/script>"""), body)

  test("a newline in a translation stays inside the JavaScript string literal"):
    val multiline = Messages.of(
      Locale.PtBr,
      Catalog(Locale.PtBr, Map("Sign in" -> CatalogEntry.Text("linha 1\nlinha 2")), Map.empty)
    )
    assertEquals(
      rendered("const label = '{{copy:framework.signIn}}';", multiline, PageTextContext.JavaScript),
      """const label = 'linha 1\nlinha 2';"""
    )

  test("every reference in the shipped pages names a framework definition"):
    val used = referenceIds(PageResources)
    assert(used.nonEmpty, "the bundled auth pages carry no translatable copy")
    val unknown = used.filter((namespace, id) =>
      namespace != "framework" || FrameworkCopy.definitions.byId(id).isEmpty
    )
    assertEquals(unknown, Nil, s"unknown auth page references: $unknown")

  test("every reference in the shipped pages has a non-pending pt-BR translation"):
    val untranslated = referenceIds(PageResources).flatMap((_, id) =>
      FrameworkCopy.definitions.byId(id).collect {
        case entry if !ptBrCatalog.messages.get(entry.key).exists(_ != CatalogEntry.Pending) => id
      }
    )
    assertEquals(untranslated, Nil, s"untranslated auth page strings: $untranslated")

  test("every reference in the shipped scripts sits inside a quoted string literal"):
    // The convention `escapeJs` relies on: escaping produces string CONTENT, so a reference used
    // as a bare expression would become a syntax error rather than a translation.
    val quoted = """['"`][^'"`\n]*\{\{copy:""".r
    val unquoted = ScriptResources.flatMap(path =>
      resource(path).linesIterator.zipWithIndex
        .filter((line, _) => line.contains("{{copy:") && quoted.findFirstIn(line).isEmpty)
        .map((line, index) => s"$path:${index + 1}: ${line.trim}")
    )
    assertEquals(unquoted, Nil, s"auth script references outside a string literal: $unquoted")

  test("app names are escaped without interpreting copy references inside the name"):
    assertEquals(
      AuthPageText.substitute(
        "<title>{{appName}}</title><h1>{{appName}}</h1>",
        ptBr,
        PageTextContext.Html,
        Some("A & <b> \" ' {{copy:framework.signIn}}")
      ),
      Right(
        "<title>A &amp; &lt;b&gt; &quot; &#39; {{copy:framework.signIn}}</title>" +
          "<h1>A &amp; &lt;b&gt; &quot; &#39; {{copy:framework.signIn}}</h1>"
      )
    )

  test("an app name in a script uses JavaScript escaping"):
    assertEquals(
      AuthPageText.substitute(
        "const title = '{{appName}}';",
        ptBr,
        PageTextContext.JavaScript,
        Some("O'Brien")
      ),
      Right("const title = 'O\\'Brien';")
    )

  test("an unnamed runtime uses translated sign-in text for the app name"):
    assertEquals(
      AuthPageText.substitute("<h1>{{appName}}</h1>", ptBr, PageTextContext.Html),
      Right("<h1>Entrar</h1>")
    )

  test("no page still carries the old English-bearing marker"):
    val legacy = PageResources.filter(path => resource(path).contains("{{t:"))
    assertEquals(legacy, Nil, s"pages still using the {{t: marker: $legacy")
