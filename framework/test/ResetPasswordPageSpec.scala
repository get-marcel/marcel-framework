package marcel.test

import io.circe.syntax.*
import munit.FunSuite

class ResetPasswordPageSpec extends FunSuite:

  // The page has no token, so it shows its unusable-link panel at once.
  private val harness = """
const vmContext = { URLSearchParams, location: new URL('http://app.test/auth/reset-password') };
const elements = {};
vmContext.document = {
  getElementById: (id) => (elements[id] ||= { style: { display: 'none' }, addEventListener() {} })
};
vmContext.history = { replaceState() {} };
const canResetPassword = JSON.parse(fs.readFileSync(process.argv[4], 'utf8'));
vmContext.fetch = async () => ({ json: async () => ({ canResetPassword }) });
vm.runInNewContext(fs.readFileSync(process.argv[3], 'utf8'), vmContext);
setImmediate(() => console.log(JSON.stringify({
  isPanelVisible: elements['unusable-link-panel'].style.display === 'block',
  canAskForLink: elements['new-link-button'].style.display === ''
})));
"""

  test("an unusable link offers a new one only when the app can email it"):
    List(true, false).foreach { canResetPassword =>
      val page = AuthScriptNode
        .run(harness, AuthScriptNode.script("reset-password.js"), canResetPassword.asJson.noSpaces)
        .hcursor
      assertEquals(page.get[Boolean]("isPanelVisible"), Right(true))
      assertEquals(page.get[Boolean]("canAskForLink"), Right(canResetPassword))
    }
