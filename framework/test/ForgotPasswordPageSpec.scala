package marcel.test

import io.circe.Json
import io.circe.syntax.*
import munit.FunSuite

class ForgotPasswordPageSpec extends FunSuite:
  private val harness = """
const search = fs.readFileSync(process.argv[4], 'utf8');
global.location = new URL('http://app.test/apps/example/auth/forgot-password' + search);
const element = () => ({ style: {}, addEventListener() {} });
const signInLink = { href: new URL('login', location.href).href };
global.document = {
  getElementById: () => element(),
  querySelector: (selector) => (selector === 'a[href="login"]' ? signInLink : null)
};
new vm.Script(fs.readFileSync(process.argv[3], 'utf8')).runInThisContext();
console.log(JSON.stringify(signInLink.href));
"""

  private def signInHrefAt(search: String): Json =
    AuthScriptNode.run(harness, AuthScriptNode.script("forgot-password.js"), search)

  test("the sign-in link forwards only the requested page"):
    val next = "next=.%2Fboards%2Fboard-1%3Faba%3Dx"
    assertEquals(
      signInHrefAt(s"?other=1&$next"),
      s"http://app.test/apps/example/auth/login?$next".asJson
    )
    assertEquals(signInHrefAt("?other=1"), "http://app.test/apps/example/auth/login".asJson)
