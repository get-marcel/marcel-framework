package marcel.cli.dev

import munit.FunSuite
import org.scalajs.ir.ScalaJSVersions
import org.scalajs.linker.interface.{ESVersion, ModuleKind}

import java.nio.file.{Files, Path}

class PageLinkerSpec extends FunSuite:

  private val directives: Map[String, String] =
    Files
      .readString(Path.of("framework/app-project/js/project.scala.template"))
      .linesIterator
      .map(_.split(" ", 4).toList)
      .collect { case List("//>", "using", key, value) => key -> value }
      .toMap

  test("the page links with the version and the settings that marcel build uses") {
    // Another js directive needs its counterpart in PageLinker.Config.
    assertEquals(
      directives.keySet.filter(_.startsWith("js")),
      Set("jsVersion", "jsEsVersionStr", "jsHeader")
    )
    assertEquals(directives.get("jsVersion"), Some(ScalaJSVersions.current))
    assertEquals(directives.get("jsEsVersionStr"), Some("es2018"))
    assertEquals(PageLinker.Config.esFeatures.esVersion, ESVersion.ES2018)
    assertEquals(PageLinker.Config.moduleKind, ModuleKind.NoModule)
  }
