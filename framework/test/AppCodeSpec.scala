package marcel.test

import marcel.entity.MarcelEntity
import marcel.runtime.db.{AppCode, Digest, EntityTables}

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

  // The digest from `app.Note` once these sources are compiled together.
  private def fingerprintOf(sources: String*): Option[Digest[Digest.Code]] =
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

  private def fingerprintIn(classes: Path): Option[Digest[Digest.Code]] =
    Using.resource(URLClassLoader(Array(classes.toUri.toURL), getClass.getClassLoader))(loader =>
      reachedFrom(loader.loadClass("app.Note"), loader)
    )

  private def reachedFrom(
      root: Class[?],
      loader: ClassLoader = getClass.getClassLoader
  ): Option[Digest[Digest.Code]] =
    AppCode.reachedFrom(Set(root), loader).get(root)

  private val original = fingerprintOf(note, label, text, page)

  test("a class has one fingerprint until the code it reaches changes"):
    assert(original.isDefined, original)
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

  test("code that can read a resource or load a class by name tells nothing"):
    val finds = List(
      "Class.forName(\"app.Label\")",
      "Text.class.getResource(\"sizes.txt\")",
      "Text.class.getClassLoader()",
      "Thread.currentThread().getContextClassLoader()",
      "java.util.ServiceLoader.load(Text.class)",
      "java.util.ResourceBundle.getBundle(\"sizes\")"
    ).map(call => s"Object found() throws Exception { return $call; }")
    finds.foreach { method =>
      assertEquals(
        fingerprintOf(note, label, text.replace("int n", s"$method int n")),
        None,
        method
      )
      assertEquals(
        fingerprintOf(note, label, text, page.replace("static", s"$method static")),
        original,
        method
      )
    }

  test("an object that takes values from around it tells nothing"):
    assertEquals(reachedFrom(AppCodeSpec.Static.getClass), Some(Digest.of()))
    assertEquals(reachedFrom(AppCodeSpec.Scaled(10).Inner.getClass), None)
    assertEquals(reachedFrom(AppCodeSpec.scaledBy(10).getClass), None)

  test("an app's entities, invariants and migrations each tell their code"):
    val roots = EntityTables.codeRoots(
      List(MarcelEntity.of[bakery.Loaf]),
      List(bakery.NamesInCapitals),
      bakery.BakeryInvariants.definedIn
    )
    val reached = AppCode.reachedFrom(roots, getClass.getClassLoader)
    assertEquals(reached.keySet, roots)
    assertEquals((Digest.of[Digest.Code]() :: reached.values.toList).distinct.size, 4)

  test("a library's class counts with the library"):
    assertEquals(reachedFrom(classOf[AppCodeSpec]), Some(Digest.of()))

  test("a class whose file is missing tells nothing"):
    val hidden = java.lang.reflect.Proxy.newProxyInstance(
      getClass.getClassLoader,
      Array(classOf[Runnable]),
      (_, _, _) => null
    )
    assertEquals(reachedFrom(hidden.getClass), None)

object AppCodeSpec:
  trait Factor:
    def factor: Int

  object Static extends Factor:
    def factor: Int = 10

  final class Scaled(scale: Int):
    object Inner extends Factor:
      def factor: Int = scale

  def scaledBy(scale: Int): Factor =
    object Local extends Factor:
      def factor: Int = scale
    Local
