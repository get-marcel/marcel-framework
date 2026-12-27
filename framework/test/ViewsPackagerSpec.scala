package marcel.server

import munit.FunSuite

import java.io.InputStream
import java.net.URLClassLoader
import java.nio.file.{Files, Path}
import java.util.zip.{ZipEntry, ZipFile, ZipOutputStream}
import scala.jdk.CollectionConverters.*
import scala.util.Using

class ViewsPackagerSpec extends FunSuite:
  private val directory = FunFixture[Path](
    _ => Files.createTempDirectory("views-packager-spec-"),
    root =>
      Using.resource(Files.walk(root))(
        _.sorted(java.util.Comparator.reverseOrder()).forEach(Files.delete(_))
      )
  )

  private def jar(path: Path, entries: (String, String)*): Path =
    Using.resource(ZipOutputStream(Files.newOutputStream(path))) { output =>
      entries.foreach { (name, content) =>
        output.putNextEntry(ZipEntry(name))
        output.write(content.getBytes)
      }
    }
    path

  private def contentOf(jar: Path): Map[String, String] =
    Using.resource(ZipFile(jar.toFile))(file =>
      file.entries.asScala
        .map(entry => entry.getName -> String(file.getInputStream(entry).readAllBytes()))
        .toMap
    )

  directory.test("the jar gains the app's views and the libraries the server lacks") { root =>
    val server = jar(
      root.resolve("server.jar"),
      "app/Shared.class" -> "server",
      "app/Same.class" -> "server",
      "marcel-views/app/Old.class" -> "an earlier build"
    )
    val views = Files.createDirectories(root.resolve("views/app"))
    val _ = Files.writeString(views.resolve("Same.class"), "view")
    val _ = Files.writeString(views.resolve("Same.tasty"), "view")
    val library = jar(
      root.resolve("library.jar"),
      "app/Shared.class" -> "library",
      "tyrian/Html.class" -> "library",
      "META-INF/versions/9/module-info.class" -> "library",
      "README" -> "library"
    )
    val packaged = root.resolve("packaged.jar")
    ViewsPackager.write(server, root.resolve("views"), List(library, server, views), packaged)
    assertEquals(
      contentOf(packaged),
      Map(
        "app/Shared.class" -> "server",
        "app/Same.class" -> "server",
        "marcel-views/app/Same.class" -> "view",
        "marcel-views/tyrian/Html.class" -> "library"
      )
    )
  }

  test("a view class comes from the views and what it shares comes from the server"):
    val own = getClass.getClassLoader
    val packaged = classOf[ViewsPackagerSpec.View].getName
    val server = new ClassLoader(own):
      override def getResourceAsStream(name: String): InputStream =
        if name.startsWith(ViewsLoader.Root) then
          val viewClass = name.stripPrefix(ViewsLoader.Root)
          if viewClass == packaged.replace('.', '/') + ".class" then
            own.getResourceAsStream(viewClass)
          else null
        else super.getResourceAsStream(name)
    val views = ViewsLoader(server)
    val loaded = views.loadClass(packaged)
    assert(loaded ne classOf[ViewsPackagerSpec.View])
    assertEquals(loaded.getClassLoader, views)
    assertEquals(
      loaded.getMethod("shared").getReturnType,
      classOf[ViewsPackagerSpec.Shared]: Class[?]
    )

  test("a server jar without views says so"):
    assert(!ViewsLoader.isPackaged(URLClassLoader(Array(), null)))

object ViewsPackagerSpec:
  final class Shared
  final class View:
    def shared: Shared = Shared()
