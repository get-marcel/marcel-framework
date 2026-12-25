package marcel.test

import io.circe.Json
import io.circe.syntax.*
import munit.FunSuite

class AccessStatusPageSpec extends FunSuite:
  private val harness = """
const scenario = JSON.parse(fs.readFileSync(process.argv[4], 'utf8'));
global.location = new URL('http://app.test/apps/example/auth/access-status' + scenario.search);
const element = () => ({
  style: {}, listeners: {}, addEventListener(type, callback) { this.listeners[type] = callback; }
});
const ids = ['status-title', 'status-body', 'request-button', 'sign-out-button', 'error-message'];
const elements = Object.fromEntries(ids.map((id) => [id, element()]));
global.document = { getElementById: (id) => elements[id], title: '' };
global.localStorage = { removeItem() {} };
const navigations = [];
global.window = { location: { set href(url) { navigations.push(url); } } };
let poll = null;
global.setInterval = (callback) => { poll = callback; return 1; };
global.clearInterval = () => { poll = null; };
const requests = [];
const pending = [];
global.fetch = (url) => new Promise((resolve) => {
  requests.push(url);
  pending.push({ url, resolve });
});
const answer = (path, status, body) => {
  const [request] = pending.splice(pending.findIndex((each) => each.url.endsWith(path)), 1);
  request.resolve({ ok: status === 200, status, json: async () => body });
};
(async () => {
  const landing = await loadLanding();
  new vm.Script(fs.readFileSync(process.argv[3], 'utf8'), {
    importModuleDynamically: (specifier) => {
      if (specifier !== './landing.js') throw new Error(`unexpected import ${specifier}`);
      return landing;
    }
  }).runInThisContext();
  await new Promise(setImmediate);
  for (const step of scenario.steps) {
    if (step.action === 'poll') poll();
    else if (step.action === 'signOut') elements['sign-out-button'].listeners.click();
    else answer(step.path, step.status, step.body);
    await new Promise(setImmediate);
  }
  console.log(JSON.stringify({ navigations, requests }));
})().catch((error) => { console.error(error); process.exitCode = 1; });
"""

  private val requested = "?next=.%2Fboards%2Fboard-1%3Faba%3Dx"

  private def membership(status: Int, standing: String = ""): Json = Json.obj(
    "path" -> "auth/membership".asJson,
    "status" -> status.asJson,
    "body" -> Json.obj("standing" -> standing.asJson)
  )

  private def visit(search: String)(steps: Json*): Json =
    AuthScriptNode.run(
      harness,
      AuthScriptNode.script("access-status.js"),
      Json.obj("search" -> search.asJson, "steps" -> steps.toList.asJson).noSpaces
    )

  private def navigations(result: Json): List[String] =
    result.hcursor.get[List[String]]("navigations").fold(throw _, identity)

  test("an Active membership opens the requested page, or the app root without one"):
    assertEquals(
      navigations(visit(requested)(membership(200, "Active"))),
      List("http://app.test/apps/example/boards/board-1?aba=x")
    )
    assertEquals(
      navigations(visit("")(membership(200, "Active"))),
      List("http://app.test/apps/example/")
    )

  test("an expired session returns to sign-in keeping the requested page"):
    assertEquals(
      navigations(visit(requested)(membership(401))),
      List(s"http://app.test/apps/example/auth/login$requested")
    )

  test("signing out drops the requested page even when a pending poll answers first"):
    List(membership(200, "Active"), membership(401)).foreach(lateAnswer =>
      val result = visit(requested)(
        membership(200, "AwaitingApproval"),
        Json.obj("action" -> "poll".asJson),
        Json.obj("action" -> "signOut".asJson),
        lateAnswer,
        Json.obj("path" -> "auth/logout".asJson, "status" -> 200.asJson)
      )
      assertEquals(navigations(result), List("http://app.test/apps/example/auth/login"))
      assertEquals(
        result.hcursor.get[List[String]]("requests"),
        Right(
          List(
            "../__marcel/auth/membership",
            "../__marcel/auth/membership",
            "../__marcel/auth/logout"
          )
        )
      )
    )
