//> using target.platform jvm

package app

import cats.effect.IO
import munit.CatsEffectSuite
import marcel.boot.*
import marcel.core.*
import marcel.entity.*
import marcel.runtime.*

import java.nio.file.Files

class RuntimeSpec extends CatsEffectSuite:

  // AppStartup.optionsIO: AppMain.opts, but an init failure fails, not hangs.
  val rt = ResourceFunFixture(
    for
      path <- IO(Files.createTempFile("marcel-test-", ".db")).toResource
      appOptions <- AppStartup.optionsIO(AppMain).toResource
      runtime <- Runtime.create(appOptions.copy(dbPath = path))
    yield runtime
  )

  rt.test("empty db on boot"): runtime =>
    runtime.currentDb.map(db =>
      assertEquals(db.rawDb.filter((_, rows) => rows.nonEmpty).keySet, Set.empty[EntityName])
    )

  rt.test("snapshot - empty cursor on boot"): runtime =>
    runtime.snapshot.map { case (_, cursor) => assertEquals(cursor, EventId("")) }

  rt.test("RuntimeUsers.register persists the user it returns"): runtime =>
    for
      userRef <- RuntimeUsers.register(runtime, "ana@example.com")
      db <- runtime.currentDb
    yield assertEquals(db.as[Schema].view[User].all.map(_.id), List(userRef))
