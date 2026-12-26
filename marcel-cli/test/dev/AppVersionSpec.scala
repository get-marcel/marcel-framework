package marcel.cli.dev

import munit.FunSuite

class AppVersionSpec extends FunSuite:

  private def version(modifiedAtMillis: Map[String, Long]) = AppVersion.of(
    SourceSnapshot(
      List("jvm/AppMain.scala", "js/App.scala").map(path =>
        SourceFile(path, modifiedAtMillis.getOrElse(path, 1L), size = 10L)
      )
    )
  )

  private val running = version(Map.empty)
  private val pageSaved = version(Map("js/App.scala" -> 2L))
  private val serverSaved = version(Map("jvm/AppMain.scala" -> 2L))

  test("a saved page is another version that the running app takes without a restart") {
    assertNotEquals(pageSaved.sources, running.sources)
    assert(!AppVersion.needsRestart(Some(running), pageSaved))
  }

  test("saved server code restarts the app") {
    assert(AppVersion.needsRestart(Some(running), serverSaved))
  }

  test("an app that stopped or never started starts for any version") {
    assert(AppVersion.needsRestart(None, running))
  }
