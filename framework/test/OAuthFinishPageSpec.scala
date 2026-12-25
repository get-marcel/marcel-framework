package marcel.test

import io.circe.Json
import io.circe.syntax.*
import munit.FunSuite

class OAuthFinishPageSpec extends FunSuite:
  private val harness = """
const scenario = JSON.parse(fs.readFileSync(process.argv[4], 'utf8'));
global.location = new URL(scenario.url);
const element = () => ({ style: {}, textContent: '', appendChild(child) { this.link = child; } });
const elements = { msg: element(), err: element() };
global.document = { getElementById: (id) => elements[id], createElement: () => ({}) };
global.sessionStorage = { getItem: () => 'browser-nonce', removeItem() {} };
global.localStorage = { setItem() {} };
global.history = { replaceState: (_, __, url) => { global.location = new URL(url, location.href); } };
global.window = { location: {} };
global.fetch = async (url) => ({
  ok: true,
  json: async () => url.endsWith('/oauth/complete')
    ? { token: 't', user: { id: 'user-ada' } }
    : { standing: 'Active' }
});
(async () => {
  const landing = await loadLanding();
  new vm.Script(fs.readFileSync(process.argv[3], 'utf8'), {
    importModuleDynamically: (specifier) => {
      if (specifier !== '../landing.js') throw new Error(`unexpected import ${specifier}`);
      return landing;
    }
  }).runInThisContext();
  await new Promise(setImmediate);
  console.log(JSON.stringify({
    landedAt: window.location.href || '',
    signInHref: elements.err.link?.href || ''
  }));
})().catch((error) => { console.error(error); process.exitCode = 1; });
"""

  private def finishAt(url: String): Json =
    AuthScriptNode.run(
      harness,
      AuthScriptNode.script("oauth-finish.js"),
      Json.obj("url" -> url.asJson).noSpaces
    )

  private val finishPage = "http://app.test/apps/example/auth/oauth/finish"
  private val next = "next=.%2Fboards%2Fboard-1%3Faba%3Dx"

  test("a matching social sign-in opens the page its return URL carries"):
    val result = finishAt(s"$finishPage?n=browser-nonce&$next#marcel_assertion=assertion")
    assertEquals(
      result.hcursor.get[String]("landedAt"),
      Right("http://app.test/apps/example/boards/board-1?aba=x")
    )

  test("a failed social sign-in links back to sign-in with the requested page"):
    val result = finishAt(s"$finishPage?n=browser-nonce&$next#marcel_oauth_error=access_denied")
    assertEquals(result.hcursor.get[String]("landedAt"), Right(""))
    assertEquals(
      result.hcursor.get[String]("signInHref"),
      Right(s"http://app.test/apps/example/auth/login?$next")
    )
