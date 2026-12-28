package marcel.cli.page

import munit.FunSuite
import org.scalajs.ir.ScalaJSVersions
import org.scalajs.linker.interface.{ESVersion, ModuleKind}

import java.nio.file.{Files, Path}
import java.util.concurrent.{CompletableFuture, TimeUnit}
import scala.concurrent.duration.Duration
import scala.concurrent.{Await, Future}

class PageLinkerSpec extends FunSuite:

  test("a fatal error in a linking task is handed over instead of lost") {
    val received = CompletableFuture[Throwable]()
    val context = PageLinker.endingOn(error =>
      val _ = received.complete(error)
    )
    val fatal = OutOfMemoryError("no heap left")
    val _ = Future(throw fatal)(using context)
    assertEquals(received.get(10, TimeUnit.SECONDS), fatal)
    assertEquals(Await.result(Future("linked")(using context), Duration(10, "s")), "linked")
  }

  private val directives: Map[String, String] =
    Files
      .readString(Path.of("framework/app-project/js/project.scala.template"))
      .linesIterator
      .map(_.split(" ", 4).toList)
      .collect { case List("//>", "using", key, value) => key -> value }
      .toMap

  test("the page links with the version and the settings of the app project") {
    // Another js directive needs its counterpart in both configurations.
    assertEquals(
      directives.keySet.filter(_.startsWith("js")),
      Set("jsVersion", "jsEsVersionStr", "jsHeader")
    )
    assertEquals(directives.get("jsVersion"), Some(ScalaJSVersions.current))
    assertEquals(directives.get("jsEsVersionStr"), Some("es2018"))
    List(PageLinker.DevelopmentConfig, PageLinker.releaseConfig("")).foreach { config =>
      assertEquals(config.esFeatures.esVersion, ESVersion.ES2018)
      assertEquals(config.moduleKind, ModuleKind.NoModule)
    }
  }
