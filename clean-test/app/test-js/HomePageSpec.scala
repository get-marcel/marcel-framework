//> using target.platform scala-js

package app

import munit.FunSuite
import marcel.policy.*
import marcel.page.*
import marcel.testkit.*

// Total-functions style (the build runs with -Werror — `.asInstanceOf[...]`
// and partial destructuring are compile errors). Match explicitly and fail on
// the unexpected branch. Ports in the returned `Cmd` are not run here.
class HomePageSpec extends FunSuite:

  val empty: Db = TestDb.of[Schema]()
  val anonCtx: AuthContext = AppAccess.buildAuthContext(None)(using empty)

  test("starter placeholder - replace with real page update tests"):
    val (_, out) =
      HomePage.update(HomePage.init, empty, Viewer.Anonymous, anonCtx, HomePage.Msg.NoOp)
    assertEquals(out, PageEffect.None)
