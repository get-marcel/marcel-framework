//> using target.platform jvm

package app

import munit.FunSuite
import marcel.testkit.*

// Total-functions style (the build runs with -Werror, so partial val
// destructuring is a compile error). Match explicitly and fail on the
// unwanted branch.
class CommandsSpec extends FunSuite:

  val empty: Db = TestDb.of[Schema]()

  test("starter placeholder - replace with real spec/handler tests"):
    assertEquals(1 + 1, 2)
