package marcel.test

import marcel.runtime.db.CompiledClass

import munit.FunSuite

import java.nio.file.Files
import javax.tools.ToolProvider
import scala.util.Using

class CompiledClassSpec extends FunSuite:
  test("a class compiled by Java has the classes it uses, its strings and its names"):
    val source = "package app; class Label { long size = 5000000000L; double ratio = 2.5;" +
      " Object text() { return new StringBuilder(\"rye\"); } }"
    val folder = Files.createTempDirectory("compiled-class-")
    val file = Files.writeString(folder.resolve("Label.java"), source)
    val arguments = List("-proc:none", "-g:none", "-d", folder.toString, file.toString)
    assertEquals(ToolProvider.getSystemJavaCompiler.run(null, null, null, arguments*), 0)
    val compiled = CompiledClass.read(Files.readAllBytes(folder.resolve("app/Label.class")))
    val references = Set("app/Label", "java/lang/Object", "java/lang/StringBuilder")
    assertEquals(compiled.references, references)
    assertEquals(
      compiled.texts,
      references ++ Set("size", "J", "ratio", "D", "text", "()Ljava/lang/Object;", "rye") ++
        Set("<init>", "()V", "(Ljava/lang/String;)V", "Code")
    )

  test("a class compiled by Scala has the classes it uses, its strings and its names"):
    val resource = bakery.Greeting.getClass.getResourceAsStream("Greeting$.class")
    val compiled = CompiledClass.read(Using.resource(resource)(_.readAllBytes()))
    assertEquals(
      compiled.references,
      Set(
        "bakery/Greeting$",
        "java/io/Serializable",
        "java/lang/Object",
        "scala/Some$",
        "scala/runtime/ModuleSerializationProxy"
      )
    )
    val texts = Set("text", "fresh today", "apply")
    assertEquals(compiled.texts.intersect(texts + "unapply"), texts)
