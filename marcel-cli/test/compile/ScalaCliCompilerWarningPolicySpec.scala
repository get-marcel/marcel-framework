package marcel.cli.compile

import marcel.cli.workspace.WorkspaceLayout
import munit.FunSuite

import java.nio.file.{Files, Path}

class ScalaCliCompilerWarningPolicySpec extends FunSuite:

  test("workspace inspection rejects a warning from a legacy -Werror workspace"):
    withWorkspace("import scala.util.Try\nobject WarningOnly") { workspace =>
      ScalaCliCompiler.withCompiled(workspace, Platform.Jvm)(_ => ())
    } match
      case Left(ScalaCliCompiler.Failure.SourcesRejected(log)) =>
        assert(log.contains("unused import"), log)
      case result => fail(s"expected warning rejection, got $result")

  test("workspace inspection accepts clean sources"):
    val result = withWorkspace("object Clean") { workspace =>
      ScalaCliCompiler.withCompiled(workspace, Platform.Jvm)(_ => ())
    }
    assertEquals(result, Right(()))

  test("a directive that scala-cli does not know is named"):
    withWorkspace("//> using unknownDirective \"x\"\nobject Clean") { workspace =>
      ScalaCliCompiler.withCompiled(workspace, Platform.Jvm)(_ => ())
    } match
      case Left(ScalaCliCompiler.Failure.SourcesRejected(log)) =>
        assert(log.contains("Unrecognized directive: unknownDirective"), log)
      case result => fail(s"expected a rejected directive, got $result")

  test("a rejected app's log has the error and none of scala-cli's hints"):
    val dependency = "//> using dep org.scalameta::munit::1.0.0\n"
    withWorkspace(dependency + "object Broken:\n  val number: Int = \"text\"") { workspace =>
      List(
        "Dependency" -> s"${dependency}object Dependency",
        "Experimental" -> "//> using target.platform jvm\nobject Experimental"
      ).foreach: (name, source) =>
        Files.writeString(workspace.root.resolve(s"jvm/$name.scala"), source): Unit
      ScalaCliCompiler.withCompiled(workspace, Platform.Jvm)(_ => ())
    } match
      case Left(ScalaCliCompiler.Failure.SourcesRejected(log)) =>
        assert(log.contains("Required: Int"), log)
        List("munit is outdated", "is experimental", "directives detected in multiple files")
          .foreach(hint => assert(!log.contains(hint), log))
      case result => fail(s"expected a type error, got $result")

  private def withWorkspace[A](source: String)(use: WorkspaceLayout => A): A =
    val root = Files.createTempDirectory("scala-cli-compiler-warning-policy-")
    try
      Files.writeString(
        root.resolve("project.scala"),
        "//> using scala 3.9.0\n//> using options \"-Werror\" \"-Wunused:all\"\n"
      ): Unit
      Files.createDirectories(root.resolve("shared")): Unit
      Files.writeString(root.resolve("shared/Main.scala"), source): Unit
      Files.createDirectories(root.resolve("jvm")): Unit
      use(WorkspaceLayout(root))
    finally deleteTree(root)

  private def deleteTree(path: Path): Unit =
    if Files.isDirectory(path) then
      val children = Files.list(path)
      try children.forEach(child => deleteTree(child))
      finally children.close()
    Files.deleteIfExists(path): Unit
