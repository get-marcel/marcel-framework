package marcel.test

import io.circe.Json
import io.circe.syntax.*
import marcel.routes.ReservedNamespace
import munit.FunSuite

class LandingScriptSpec extends FunSuite:
  private val appRoot = "http://app.test/apps/example/"

  private val harness = """
const scenario = JSON.parse(fs.readFileSync(process.argv[3], 'utf8'));
global.location = new URL('http://app.test/apps/example/auth/reset-password?next=from-page');
(async () => {
  const landing = (await loadLanding()).namespace;
  const destinations = scenario.nexts.map((next) => landing.destinationUrl(next));
  const landings = [];
  for (const [standing, next] of scenario.landings) {
    global.fetch = async () => ({ ok: true, json: async () => ({ standing }) });
    landings.push(await landing.landingUrl(next));
  }
  global.fetch = async () => ({ ok: true, json: async () => ({ standing: 'Active' }) });
  console.log(JSON.stringify({ destinations, landings, withoutNext: await landing.landingUrl() }));
})().catch((error) => { console.error(error); process.exitCode = 1; });
"""

  private def run(
      nexts: List[Option[String]],
      landings: List[(String, Option[String])],
      signedInPath: String = "/"
  ): Json =
    AuthScriptNode.runAt(
      signedInPath,
      harness,
      Json.obj("nexts" -> nexts.asJson, "landings" -> landings.asJson).noSpaces
    )

  private def destinations(nexts: List[Option[String]]): List[String] =
    run(nexts, Nil).hcursor.get[List[String]]("destinations").fold(throw _, identity)

  test("a next naming a page of the app lands on that page with its query"):
    assertEquals(
      destinations(
        List(
          Some("quadros/123"),
          Some("./quadros/123?aba=x"),
          Some("./?tab=history"),
          Some("./help:faq")
        )
      ),
      List(
        s"${appRoot}quadros/123",
        s"${appRoot}quadros/123?aba=x",
        s"$appRoot?tab=history",
        s"${appRoot}help:faq"
      )
    )

  test("a next that resolves outside the app's pages lands on the app root"):
    val escapes = List(
      "//evil.test/x",
      "/\\evil.test/x",
      "https://evil.test/apps/example/x",
      "http://app.test/apps/example/x",
      "//app.test/apps/example/x",
      "/apps/example/x",
      "../other-app/x",
      "/apps/example-other/x",
      "quadros/123#aba",
      "quadros/123#",
      "auth/login",
      ".//auth/login",
      "x/..//__marcel/y",
      "__marcel/anything",
      "%5F_marcel/anything"
    )
    val reserved = ReservedNamespace.values.toList.map(namespace => s"${namespace.segment}/x")
    val nexts = (escapes ++ reserved).map(Some(_)) ++ List(None, Some(""))
    assertEquals(destinations(nexts), nexts.map(_ => appRoot))

  test("landing keeps next through the access status until the membership is Active"):
    val result = run(
      Nil,
      List(
        "AwaitingApproval" -> Some("./quadros/123"),
        "AwaitingApproval" -> None,
        "Active" -> Some("./quadros/123"),
        "Active" -> None
      )
    )
    assertEquals(
      result.hcursor.get[List[String]]("landings"),
      Right(
        List(
          s"${appRoot}auth/access-status?next=.%2Fquadros%2F123",
          s"${appRoot}auth/access-status",
          s"${appRoot}quadros/123",
          appRoot
        )
      )
    )

  test("a person without a valid next lands where the app opens, even when its root is static"):
    val result = run(
      List(None, Some("auth/login"), Some("quadros/123")),
      List("Active" -> None),
      signedInPath = "/exercises"
    ).hcursor
    assertEquals(
      result.get[List[String]]("destinations"),
      Right(List(s"${appRoot}exercises", s"${appRoot}exercises", s"${appRoot}quadros/123"))
    )
    assertEquals(result.get[List[String]]("landings"), Right(List(s"${appRoot}exercises")))

  test("landing without a next ignores the next in the page's own query"):
    assertEquals(run(Nil, Nil).hcursor.get[String]("withoutNext"), Right(appRoot))
