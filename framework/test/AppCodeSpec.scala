package marcel.test

import marcel.runtime.db.AppCode

import munit.FunSuite

import java.net.URLClassLoader
import java.nio.file.{Files, Path}
import javax.tools.ToolProvider
import scala.util.Using

class AppCodeSpec extends FunSuite:
  private val note = "package app; public class Note { static int size() { return Label.size(); } }"
  private val label = "package app; class Label { static int size() { return Text.SIZES[0].n; } }"
  private val text =
    "package app; class Text { int n = 1; static Text[] SIZES = { new Text() }; }"
  private val page = "package app; class Page { static int size() { return Note.size(); } }"

  /** The fingerprint from `app.Note` once these sources are compiled together. */
  private def fingerprintOf(sources: String*): Option[String] =
    val folder = Files.createTempDirectory("app-code-")
    val files = sources.toList.zipWithIndex.map { (source, index) =>
      val name = source.split("class ")(1).takeWhile(_ != ' ')
      val file = Files.createDirectories(folder.resolve(s"$index")).resolve(s"$name.java")
      Files.writeString(file, source).toString
    }
    val classes = Files.createDirectories(folder.resolve("classes"))
    val arguments = List("-proc:none", "-d", classes.toString) ++ files
    assertEquals(ToolProvider.getSystemJavaCompiler.run(null, null, null, arguments*), 0)
    fingerprintIn(classes)

  private def fingerprintIn(classes: Path): Option[String] =
    Using.resource(URLClassLoader(Array(classes.toUri.toURL), getClass.getClassLoader))(loader =>
      AppCode(loader).fingerprintFrom(loader.loadClass("app.Note"))
    )

  private val original = fingerprintOf(note, label, text, page)

  test("a class has one fingerprint until the code it reaches changes"):
    assert(original.exists(_.nonEmpty), original)
    val edited = List(
      List(note.replace("size();", "size() + 1;"), label, text, page),
      List(note, label.replace("[0]", "[1]"), text, page),
      List(note, label, text.replace("n = 1", "n = 2"), page)
    ).map(fingerprintOf(_*))
    assertEquals((original :: edited).distinct.size, 4)

  test("code that the class does not reach, and lines that moved, leave the fingerprint alone"):
    assertEquals(fingerprintOf(note, label, text), original)
    assertEquals(fingerprintOf(note, label, text, page.replace("size();", "size() + 1;")), original)
    assertEquals(fingerprintOf(note, label.replace("{ ", "{\n\n"), text, page), original)

  test("constants of every kind are read"):
    val numbers = "long l = 5000000000L; double d = 2.5; float f = 1.5f; int i = 100000;" +
      " Runnable r = () -> System.out.println(\"x\" + l + d); Class<?> c = int[][].class;"
    assert(fingerprintOf(note, label, text.replace("int n", s"$numbers int n")) != original)

  test("a Scala class of an app is read, and a library's counts with the library"):
    val appCode = AppCode(getClass.getClassLoader)
    assert(appCode.fingerprintFrom(classOf[munit.FunSuite]).exists(_.nonEmpty))
    assertEquals(appCode.fingerprintFrom(classOf[AppCodeSpec]), Some(""))

  test("a class whose file is missing has no fingerprint"):
    val hidden = java.lang.reflect.Proxy.newProxyInstance(
      getClass.getClassLoader,
      Array(classOf[Runnable]),
      (_, _, _) => null
    )
    assertEquals(AppCode(getClass.getClassLoader).fingerprintFrom(hidden.getClass), None)
