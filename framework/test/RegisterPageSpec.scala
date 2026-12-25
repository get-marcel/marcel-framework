package marcel.test

import io.circe.Json
import io.circe.syntax.*
import munit.FunSuite

class RegisterPageSpec extends FunSuite:
  private val harness = """
const scenario = JSON.parse(fs.readFileSync(process.argv[4], 'utf8'));
global.location = new URL('http://app.test/apps/example/auth/register' + scenario.search);
const element = () => ({
  style: {}, listeners: {}, value: '',
  addEventListener(type, callback) { this.listeners[type] = callback; }
});
const elements = Object.fromEntries(
  ['f', 'go', 'err', 'email', 'password', 'closed'].map((id) => [id, element()])
);
const signInLink = { href: new URL('login', location.href).href };
global.document = {
  getElementById: (id) => elements[id],
  querySelector: (selector) => (selector === 'a[href="login"]' ? signInLink : null)
};
global.localStorage = { setItem() {} };
const navigations = [];
global.window = { location: { set href(url) { navigations.push(url); } } };
global.fetch = async (url) => ({
  ok: true,
  json: async () => url.endsWith('/auth/config')
    ? { allowPublicRegistration: true }
    : url.endsWith('/auth/register')
      ? { token: 't', user: { id: 'user-ada' } }
      : { standing: scenario.standing }
});
(async () => {
  const landing = await loadLanding();
  new vm.Script(fs.readFileSync(process.argv[3], 'utf8'), {
    importModuleDynamically: (specifier) => {
      if (specifier !== './landing.js') throw new Error(`unexpected import ${specifier}`);
      return landing;
    }
  }).runInThisContext();
  const signInHref = signInLink.href;
  await elements.f.listeners.submit({ preventDefault() {} });
  console.log(JSON.stringify({ signInHref, navigations }));
})().catch((error) => { console.error(error); process.exitCode = 1; });
"""

  private val next = "next=.%2Fboards%2Fboard-1%3Faba%3Dx"

  private def register(search: String, standing: String): Json =
    AuthScriptNode.run(
      harness,
      AuthScriptNode.script("register.js"),
      Json.obj("search" -> search.asJson, "standing" -> standing.asJson).noSpaces
    )

  test("registering opens the requested page once the membership is Active"):
    assertEquals(
      register(s"?$next", "Active").hcursor.get[List[String]]("navigations"),
      Right(List("http://app.test/apps/example/boards/board-1?aba=x"))
    )
    assertEquals(
      register(s"?$next", "AwaitingApproval").hcursor.get[List[String]]("navigations"),
      Right(List(s"http://app.test/apps/example/auth/access-status?$next"))
    )

  test("registering without a requested page opens the app root"):
    assertEquals(
      register("?other=1", "Active").hcursor.get[List[String]]("navigations"),
      Right(List("http://app.test/apps/example/"))
    )

  test("the sign-in link forwards only the requested page"):
    assertEquals(
      register(s"?other=1&$next", "Active").hcursor.get[String]("signInHref"),
      Right(s"http://app.test/apps/example/auth/login?$next")
    )
    assertEquals(
      register("?other=1", "Active").hcursor.get[String]("signInHref"),
      Right("http://app.test/apps/example/auth/login")
    )
