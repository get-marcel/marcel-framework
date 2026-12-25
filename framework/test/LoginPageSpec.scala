package marcel.test

import io.circe.{Decoder, Json}
import io.circe.syntax.*
import munit.FunSuite
import org.jsoup.Jsoup

import java.nio.charset.StandardCharsets
import scala.jdk.CollectionConverters.*

class LoginPageSpec extends FunSuite:
  private val markup = AuthScriptNode.resource("login.html")
  private val page = Jsoup.parse(markup)
  private val script = AuthScriptNode.script("login.js")

  private def run(steps: Json*): List[Json] =
    LoginPageBrowser.runWith(markup, script)(steps*)

  private def success(methods: String*): Json = Json.obj(
    "status" -> 200.asJson,
    "body" -> Json.obj(
      "loginMethods" -> methods.toList.asJson,
      "canResetPassword" -> true.asJson,
      "allowPublicRegistration" -> true.asJson,
      "oauthStartUrl" -> "https://broker.test/oauth".asJson,
      "oauthAppId" -> "app-id".asJson
    )
  )

  private case class LoginState(
      isLoading: Boolean = false,
      isErrorVisible: Boolean = false,
      isRetryDisabled: Boolean = false,
      isFormVisible: Boolean = false,
      isForgotVisible: Boolean = false,
      isRegistrationVisible: Boolean = false
  ) derives Decoder

  private def state(snapshot: Json): LoginState =
    snapshot.as[LoginState].fold(throw _, identity)

  test("HTML and pending request show only loading; Google success has its icon and OAuth link"):
    val snapshots = run(success("google"))
    assert(page.select("#config-loading[role=status] .spinner[aria-hidden=true]").size() == 1)
    assertEquals(state(snapshots.head), LoginState(isLoading = true))
    assertEquals(state(snapshots(1)), LoginState(isLoading = true, isRetryDisabled = true))
    assertEquals(state(snapshots.last), LoginState())
    val social = snapshots.last.hcursor.downField("social").downN(0)
    assertEquals(social.get[String]("target"), Right("_top"))
    assertEquals(
      social.get[String]("href"),
      Right(
        "https://broker.test/oauth/google/start?return=http%3A%2F%2Fapp.test%2Fapps%2Fexample%2Fauth%2Foauth%2Ffinish%3Fn%3Dbrowser-nonce&app=app-id"
      )
    )
    assertEquals(social.downField("children").downN(0).get[String]("tag"), Right("svg"))
    assertEquals(
      social.downField("children").downN(1).get[String]("text"),
      Right("Continue with Google")
    )

  private val requestedSearch = "?next=.%2Fquadros%2F123%3Faba%3Dx"

  test("the requested page rides along the OAuth return and the password links"):
    val requested = LoginPageBrowser
      .runWith(markup, script, search = requestedSearch)(success("email", "google"))
      .last
    assertEquals(
      requested.hcursor.downField("social").downN(1).get[String]("href"),
      Right(
        "https://broker.test/oauth/google/start?return=http%3A%2F%2Fapp.test%2Fapps%2Fexample%2Fauth%2Foauth%2Ffinish%3Fn%3Dbrowser-nonce%26next%3D.%252Fquadros%252F123%253Faba%253Dx&app=app-id"
      )
    )
    assertEquals(
      requested.hcursor.get[String]("registrationHref"),
      Right(s"http://app.test/apps/example/auth/register$requestedSearch")
    )
    assertEquals(
      requested.hcursor.get[String]("forgotHref"),
      Right(s"http://app.test/apps/example/auth/forgot-password$requestedSearch")
    )
    val plain = run(success("email", "google")).last
    assertEquals(
      plain.hcursor.downField("social").downN(1).get[String]("href"),
      Right(
        "https://broker.test/oauth/google/start?return=http%3A%2F%2Fapp.test%2Fapps%2Fexample%2Fauth%2Foauth%2Ffinish%3Fn%3Dbrowser-nonce&app=app-id"
      )
    )
    assertEquals(
      plain.hcursor.get[String]("registrationHref"),
      Right("http://app.test/apps/example/auth/register")
    )
    assertEquals(
      plain.hcursor.get[String]("forgotHref"),
      Right("http://app.test/apps/example/auth/forgot-password")
    )

  test("the password links forward only the requested page from the sign-in query"):
    val withOther = LoginPageBrowser
      .runWith(markup, script, search = "?other=1&next=.%2Fquadros%2F123")(success("email"))
      .last
    assertEquals(
      withOther.hcursor.get[String]("registrationHref"),
      Right("http://app.test/apps/example/auth/register?next=.%2Fquadros%2F123")
    )
    val otherOnly =
      LoginPageBrowser.runWith(markup, script, search = "?other=1")(success("email")).last
    assertEquals(
      otherOnly.hcursor.get[String]("forgotHref"),
      Right("http://app.test/apps/example/auth/forgot-password")
    )

  test("the links carry the requested page before the configuration answers"):
    val beforeConfig = LoginPageBrowser.runWith(markup, script, search = requestedSearch)()(1)
    assertEquals(
      beforeConfig.hcursor.get[String]("registrationHref"),
      Right(s"http://app.test/apps/example/auth/register$requestedSearch")
    )

  private def landingAfterPasswordSignIn(standing: String): Json =
    val signedIn = Json.obj(
      "status" -> 200.asJson,
      "body" -> Json.obj("token" -> "t".asJson, "user" -> Json.obj("id" -> "user-ada".asJson))
    )
    val membership =
      Json.obj("status" -> 200.asJson, "body" -> Json.obj("standing" -> standing.asJson))
    LoginPageBrowser
      .runWith(
        markup,
        script,
        search = "?next=.%2Fboards%2Fboard-1%3Faba%3Dx",
        requestsAfterConfig = List(
          "../__marcel/auth/login",
          "http://app.test/apps/example/__marcel/auth/membership"
        )
      )(
        success("email"),
        Json.obj("action" -> "submit".asJson),
        signedIn,
        membership
      )
      .last

  test("a password sign-in opens the requested page once the membership is Active"):
    assertEquals(
      landingAfterPasswordSignIn("Active").hcursor.get[String]("landedAt"),
      Right("http://app.test/apps/example/boards/board-1?aba=x")
    )
    assertEquals(
      landingAfterPasswordSignIn("AwaitingApproval").hcursor.get[String]("landedAt"),
      Right("http://app.test/apps/example/auth/access-status?next=.%2Fboards%2Fboard-1%3Faba%3Dx")
    )

  test("email-only and mixed methods retain password links and a separator only for mixed login"):
    val email = run(success("email")).last
    assertEquals(
      state(email),
      LoginState(isFormVisible = true, isForgotVisible = true, isRegistrationVisible = true)
    )
    assertEquals(email.hcursor.get[Boolean]("emailFocused"), Right(true))
    assertEquals(email.hcursor.get[List[Json]]("social"), Right(Nil))
    val mixed = run(success("email", "google", "github")).last
    assertEquals(
      state(mixed),
      LoginState(isFormVisible = true, isForgotVisible = true, isRegistrationVisible = true)
    )
    val social = mixed.hcursor.get[List[Json]]("social").fold(throw _, identity)
    assertEquals(
      social.map(_.hcursor.get[String]("tag")),
      List(Right("div"), Right("a"), Right("a"))
    )
    assertEquals(social.head.hcursor.get[String]("text"), Right("or"))

  test("HTTP, network, malformed JSON, invalid methods and timeout fail closed and can retry"):
    val failures = List(
      Json.obj("status" -> 503.asJson),
      Json.obj("action" -> "network".asJson),
      Json.obj("action" -> "json".asJson, "status" -> 200.asJson),
      success("unknown"),
      success(),
      success("google").deepMerge(
        Json.obj("body" -> Json.obj("loginMethods" -> List(List("google")).asJson))
      ),
      Json.obj("action" -> "timeout".asJson)
    )
    failures.foreach(failure =>
      val snapshots = run(failure, Json.obj("action" -> "retry".asJson), success("google"))
      assertEquals(state(snapshots(2)), LoginState(isErrorVisible = true))
      assertEquals(snapshots(2).hcursor.get[Boolean]("retryFocused"), Right(true))
      assertEquals(state(snapshots(3)), LoginState(isLoading = true, isRetryDisabled = true))
      assertEquals(state(snapshots.last), LoginState())
      assertEquals(snapshots.last.hcursor.get[List[Json]]("social").map(_.size), Right(1))
      assertEquals(snapshots.last.hcursor.get[Boolean]("socialFocused"), Right(true))
    )

  private def frozen(name: String): String =
    val stream = getClass.getClassLoader
      .getResourceAsStream(s"auth-login-before-loading/$name")
    try new String(stream.readAllBytes(), StandardCharsets.UTF_8)
    finally stream.close()

  test("the bundled script upgrades prior custom HTML with loading, retry and working methods"):
    val priorPage = frozen("login.html")
    val snapshots = LoginPageBrowser.runWith(priorPage, script)(
      Json.obj("status" -> 503.asJson),
      Json.obj("action" -> "retry".asJson),
      success("google")
    )
    assertEquals(state(snapshots(1)), LoginState(isLoading = true, isRetryDisabled = true))
    assertEquals(snapshots(1).hcursor.get[Boolean]("hasSubmitHandler"), Right(true))
    assertEquals(state(snapshots(2)), LoginState(isErrorVisible = true))
    assertEquals(state(snapshots.last), LoginState())
    assertEquals(snapshots.last.hcursor.get[List[Json]]("social").map(_.size), Right(1))
    val icon = snapshots.last.hcursor.downField("social").downN(0).downField("children").downN(0)
    assertEquals(icon.get[String]("width"), Right("20"))
    assertEquals(icon.get[String]("height"), Right("20"))
    val email = LoginPageBrowser.runWith(priorPage, script)(success("email")).last
    assertEquals(
      state(email),
      LoginState(isFormVisible = true, isForgotVisible = true, isRegistrationVisible = true)
    )
    assertEquals(email.hcursor.get[Boolean]("hasSubmitHandler"), Right(true))

  test("custom HTML can omit optional password-reset and registration links"):
    val customPage = Jsoup.parse(frozen("login.html"))
    val _ = customPage.select("#forgot-password-link, #alt").remove()
    val result =
      LoginPageBrowser.runWith(customPage.outerHtml(), script)(success("email", "google")).last
    assertEquals(state(result), LoginState(isFormVisible = true))
    assertEquals(result.hcursor.get[List[Json]]("social").map(_.size), Right(2))
    assertEquals(result.hcursor.get[Boolean]("hasSubmitHandler"), Right(true))

  test("a failed retry restores keyboard focus to the retry action"):
    val failure = Json.obj("status" -> 503.asJson)
    val snapshots = run(failure, Json.obj("action" -> "retry".asJson), failure)
    assertEquals(state(snapshots.last), LoginState(isErrorVisible = true))
    assertEquals(snapshots.last.hcursor.get[Boolean]("retryFocused"), Right(true))

private[test] object LoginPageBrowser extends munit.Assertions:
  private def initialElements(markup: String): Json = Jsoup
    .parse(markup)
    .select("[id]")
    .asScala
    .map(element =>
      element.id() -> Json.obj(
        "hidden" -> element.hasAttr("hidden").asJson,
        "style" -> element.attr("style").asJson,
        "links" -> element.select("a[href]").asScala.map(_.attr("href")).toList.asJson
      )
    )
    .toMap
    .asJson

  private val harness = """
const scenario = JSON.parse(fs.readFileSync(process.argv[4], 'utf8'));
class Element {
  constructor() { this.children = []; this.style = {}; this.listeners = {}; this.hidden = false; this.disabled = false; this.value = ''; }
  appendChild(child) { this.children.push(child); register(child); }
  before(child) { register(child); }
  addEventListener(type, callback) { this.listeners[type] = callback; }
  setAttribute(name, value) { this[name] = value; }
  focus() { activeElement = this; }
  querySelector(tag) { return this.children.find((child) => child.tag === tag); }
}
class Anchor extends Element {
  constructor(href) { super(); this.tag = 'a'; this.href = href; }
}
const pageUrl = 'http://app.test/apps/example/auth/login' + scenario.search;
let activeElement;
const elements = Object.fromEntries(Object.entries(scenario.elements).map(([id, initial]) => {
  const element = new Element();
  element.hidden = initial.hidden;
  if (initial.style.includes('display: none')) element.style.display = 'none';
  element.children = initial.links.map((link) => new Anchor(new URL(link, pageUrl).href));
  return [id, element];
}));
const register = (node) => { if (node.id) elements[node.id] = node; node.children.forEach(register); };
global.document = {
  getElementById: (id) => elements[id] || null,
  createElement: (tag) => Object.assign(new Element(), { tag }),
  createElementNS: (_, tag) => Object.assign(new Element(), { tag })
};
global.location = new URL(pageUrl);
global.window = { crypto: { randomUUID: () => 'browser-nonce' }, location: {} };
global.sessionStorage = { setItem() {} };
global.localStorage = { setItem() {} };
const requests = [];
const pending = [];
global.fetch = (path, init) => new Promise((resolve, reject) => {
  requests.push(path);
  const request = { resolve, reject };
  pending.push(request);
  init?.signal?.addEventListener('abort', () => {
    pending.splice(pending.indexOf(request), 1);
    reject(new Error('timeout'));
  });
});
let timeout;
global.setTimeout = (callback) => { timeout = callback; return 1; };
global.clearTimeout = () => { timeout = null; };
const isVisible = (id) => !!elements[id] && !elements[id].hidden && elements[id].style.display !== 'none';
const linkOf = (id) => elements[id]?.querySelector('a')?.href || '';
const snapshot = () => ({
  isLoading: isVisible('config-loading'),
  isErrorVisible: isVisible('config-error'),
  isRetryDisabled: elements['retry-config']?.disabled === true,
  isFormVisible: isVisible('f'),
  isForgotVisible: isVisible('forgot-password-link'),
  isRegistrationVisible: isVisible('alt'),
  forgotHref: linkOf('forgot-password-link'),
  registrationHref: linkOf('alt'),
  landedAt: window.location.href || '',
  hasSubmitHandler: typeof elements.f.listeners.submit === 'function',
  emailFocused: activeElement === elements.email,
  retryFocused: activeElement === elements['retry-config'],
  socialFocused: activeElement === elements.social.children.find((node) => node.tag === 'a'),
  social: elements.social.children.map((node) => ({
    tag: node.tag, text: node.textContent || '', href: node.href || '', target: node.target || '',
    children: node.children.map((child) => ({tag: child.tag, text: child.textContent || '', width: child.width, height: child.height}))
  }))
});
const flush = () => new Promise(setImmediate);
(async () => {
  const landing = await loadLanding();
  const snapshots = [snapshot()];
  new vm.Script(fs.readFileSync(process.argv[3], 'utf8'), {
    importModuleDynamically: (specifier) => {
      if (specifier !== './landing.js') throw new Error(`unexpected import ${specifier}`);
      return landing;
    }
  }).runInThisContext();
  snapshots.push(snapshot());
  for (const step of scenario.steps) {
    if (step.action === 'retry') elements['retry-config'].listeners.click();
    else if (step.action === 'submit') elements.f.listeners.submit({ preventDefault() {} });
    else if (step.action === 'timeout') timeout();
    else if (step.action === 'network') pending.shift().reject(new Error('offline'));
    else {
      pending.shift().resolve({
        ok: step.status === 200,
        json: async () => { if (step.action === 'json') throw new SyntaxError(); return step.body; }
      });
    }
    await flush();
    snapshots.push(snapshot());
  }
  console.log(JSON.stringify({ snapshots, requests }));
})().catch((error) => { console.error(error); process.exitCode = 1; });
"""

  def runWith(
      markup: String,
      pageScript: String,
      search: String = "",
      requestsAfterConfig: List[String] = Nil
  )(steps: Json*): List[Json] =
    val scenario = Json.obj(
      "elements" -> initialElements(markup),
      "search" -> search.asJson,
      "steps" -> steps.toList.asJson
    )
    val result = AuthScriptNode.run(harness, pageScript, scenario.noSpaces)
    val configRequests = List.fill(
      1 + steps.count(_.hcursor.get[String]("action").contains("retry"))
    )("../__marcel/auth/config")
    assertEquals(
      result.hcursor.get[List[String]]("requests"),
      Right(configRequests ++ requestsAfterConfig)
    )
    result.hcursor.get[List[Json]]("snapshots").fold(throw _, identity)
