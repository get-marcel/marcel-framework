package marcel.cli.scaffold

import munit.FunSuite

import java.nio.file.{Files, Path}
import scala.collection.mutable.ListBuffer
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

final class AppProjectTemplateSpec extends FunSuite:
  override val munitTimeout: Duration = 20.minutes

  private val framework = Path.of(".").toAbsolutePath.normalize.resolve("framework")
  private val resolutionScript = framework.resolve("scripts/check-app-project-resolution.sh")

  private val temporaryDirectories = ListBuffer.empty[Path]

  private def temporaryDirectory(prefix: String): Path =
    val directory = Files.createTempDirectory(prefix)
    temporaryDirectories += directory
    directory

  override def afterEach(context: AfterEach): Unit =
    temporaryDirectories.foreach(FrameworkJars.deleteTree)
    temporaryDirectories.clear()

  private def render(versionFlag: String): (Int, Path) =
    val workspace = temporaryDirectory("app-project-template-spec")
    (FrameworkJars.runVersionTool("render", versionFlag, workspace.toString)._1, workspace)

  private def projectFile(workspace: Path, relativePath: String): String =
    Files.readString(workspace.resolve(relativePath))

  private def versionOf(versionFlag: String): String =
    FrameworkJars.runVersionTool("print", versionFlag)._2

  test("rendering writes the root, jvm and js project files") {
    val (status, workspace) = render("--release")

    assertEquals(status, 0)
    val rendered = Files.walk(workspace).iterator.asScala.filter(Files.isRegularFile(_)).toList
    assertEquals(
      rendered.map(workspace.relativize(_).toString).sorted,
      List("js/project.scala", "jvm/project.scala", "project.scala")
    )
  }

  test("each platform file depends on the framework at the version it derives") {
    List("--release", "--dev").foreach { versionFlag =>
      val (_, workspace) = render(versionFlag)
      val dependency =
        s"""//> using dep "dev.marcel::marcel-framework::${versionOf(versionFlag)}"""

      assert(projectFile(workspace, "jvm/project.scala").contains(dependency + "\""), versionFlag)
      assert(projectFile(workspace, "js/project.scala").contains(dependency + ","), versionFlag)
      assert(!projectFile(workspace, "project.scala").contains("marcel-framework"), versionFlag)
    }
  }

  test("generated-app JS links at ES2018 so Unicode regex classes work") {
    val (_, workspace) = render("--release")

    assert(
      projectFile(workspace, "js/project.scala").linesIterator
        .contains("//> using jsEsVersionStr es2018"),
      projectFile(workspace, "js/project.scala")
    )
  }

  test("no placeholder survives rendering") {
    val (_, workspace) = render("--release")

    List("project.scala", "jvm/project.scala", "js/project.scala").foreach { relativePath =>
      assert(!projectFile(workspace, relativePath).contains("@"), relativePath)
    }
  }

  test("a version kind other than --release or --dev is refused and nothing is written") {
    List("1.2.3", "latest", "").foreach { versionFlag =>
      val workspace = temporaryDirectory("app-project-template-spec")
      val (status, message) =
        FrameworkJars.runVersionTool("render", versionFlag, workspace.toString)

      assertNotEquals(status, 0, versionFlag)
      assert(message.contains("usage"), message)
      assertEquals(Files.list(workspace).count, 0L, versionFlag)
    }
  }

  test("a pinned render writes the given version, even when it is not the tree's") {
    val workspace = temporaryDirectory("app-project-template-spec")

    val (status, output) =
      FrameworkJars.runVersionTool("render-pinned", "43.0.2", workspace.toString)

    assertEquals(status, 0, output)
    List("jvm/project.scala" -> "\"", "js/project.scala" -> ",").foreach {
      (relativePath, terminator) =>
        assert(
          projectFile(workspace, relativePath)
            .contains(s"""//> using dep "dev.marcel::marcel-framework::43.0.2$terminator"""),
          relativePath
        )
    }
    assertEquals(
      projectFile(workspace, "project.scala"),
      Files.readString(framework.resolve("app-project/project.scala.template"))
    )
  }

  test("a pinned render accepts a dev version") {
    val workspace = temporaryDirectory("app-project-template-spec")

    val (status, output) =
      FrameworkJars.runVersionTool("render-pinned", "43.0.2+dev.0123456789ab", workspace.toString)

    assertEquals(status, 0, output)
    assert(
      projectFile(workspace, "jvm/project.scala")
        .contains("""//> using dep "dev.marcel::marcel-framework::43.0.2+dev.0123456789ab""""),
      projectFile(workspace, "jvm/project.scala")
    )
  }

  test("a pinned render refuses a malformed version and writes nothing") {
    List("latest", "1.2", "01.2.3", "1.2.3+dev.xyz", "").foreach { version =>
      val workspace = temporaryDirectory("app-project-template-spec")
      val (status, message) =
        FrameworkJars.runVersionTool("render-pinned", version, workspace.toString)

      assertNotEquals(status, 0, version)
      assert(message.contains("usage"), message)
      assertEquals(Files.list(workspace).count, 0L, version)
    }
  }

  test("a render names the settings of the author that it drops, and only once") {
    val workspace = temporaryDirectory("app-project-template-spec")
    def pinnedRender(version: String) =
      FrameworkJars.runVersionTool("render-pinned", version, workspace.toString)
    def edit(relativePath: String, replaced: String, replacement: String): Unit =
      val previous = projectFile(workspace, relativePath)
      assert(previous.contains(replaced), previous)
      val _ =
        Files.writeString(workspace.resolve(relativePath), previous.replace(replaced, replacement))
    assertEquals(pinnedRender("43.0.2"), (0, ""))
    edit(
      "project.scala",
      "\"-Xmax-inlines:512\"",
      "\"-Xmax-inlines:1024\" -language:strictEquality"
    )
    edit(
      "jvm/project.scala",
      "//> using dep",
      "//> using repository jitpack\n//> using dep com.lihaoyi::os-lib:0.11.4\n//> using dep"
    )

    val (status, output) = pinnedRender("43.0.3")

    assertEquals(status, 0, output)
    assertEquals(
      output.linesIterator.filter(_.startsWith("  ")).toList.sorted,
      List(
        "  dep com.lihaoyi::os-lib:0.11.4",
        "  options \"-Xmax-inlines:1024\"",
        "  options -language:strictEquality",
        "  repository jitpack"
      )
    )
    assert(output.contains("app-deps.scala"), output)
    assertEquals(pinnedRender("43.0.3"), (0, ""))
  }

  test("a framework update that adds an option and changes versions drops nothing") {
    val workspace = temporaryDirectory("app-project-template-spec")
    val _ = Files.writeString(
      workspace.resolve("project.scala"),
      "//> using scala 3.8.0\n//> using options \"-deprecation\" \"-feature\"\n"
    )
    val _ = Files.writeString(
      Files.createDirectory(workspace.resolve("js")).resolve("project.scala"),
      """//> using jsVersion 1.21.0
        |//> using dep "dev.marcel::marcel-framework::43.0.1"
        |""".stripMargin
    )

    assertEquals(
      FrameworkJars.runVersionTool("render-pinned", "43.0.2", workspace.toString),
      (0, "")
    )
  }

  test("a relative workspace is refused and nothing is written under the framework") {
    val (status, message) =
      FrameworkJars.runVersionTool("render", "--release", "relative-workspace")

    assertNotEquals(status, 0)
    assert(message.contains("usage"), message)
    assert(!Files.exists(framework.resolve("app-project/relative-workspace")))
  }

  test("a rendered app resolves the framework from a file repository on both platforms") {
    val repository = temporaryDirectory("app-project-file-repository")
    val (publishStatus, publishOutput) =
      FrameworkJars.runVersionTool("publish", "--dev", repository.toString)
    assertEquals(publishStatus, 0, publishOutput)
    val isolatedResolution = Map(
      "COURSIER_REPOSITORIES" -> s"central|file://$repository",
      "MARCEL_IVY2_HOME" -> temporaryDirectory("app-project-ivy").toString
    )

    val (status, output) = FrameworkJars.runScript(resolutionScript, isolatedResolution, "--dev")

    assertEquals(status, 0, output)
    assert(output.contains(s"resolves framework ${versionOf("--dev")}"), output)
    assert(
      "scala-js links snabbdom \\S*io[./]github[./]felipehummel[./]scala-js-snabbdom".r
        .findFirstIn(output)
        .isDefined,
      output
    )
  }

  test("a repository publication is skipped when complete and redone when incomplete") {
    val repository = temporaryDirectory("app-project-file-repository")
    def publish() = FrameworkJars.runVersionTool("publish", "--dev", repository.toString)
    val descriptor = repository.resolve(
      s"dev/marcel/marcel-framework_sjs1_3/${versionOf("--dev")}" +
        s"/marcel-framework_sjs1_3-${versionOf("--dev")}.pom"
    )
    assertEquals(publish()._1, 0)

    val (_, skipped) = publish()
    Files.delete(descriptor)
    val (status, republished) = publish()

    assert(skipped.contains("already in"), skipped)
    assertEquals(status, 0, republished)
    assert(!republished.contains("already in"), republished)
    assert(Files.exists(descriptor))
  }

  test("an ivy-local publication is skipped when complete and redone when incomplete") {
    val ivyHome = temporaryDirectory("app-project-ivy")
    val isolatedIvy = Map("MARCEL_IVY2_HOME" -> ivyHome.toString)
    def publish() = FrameworkJars.runScript(
      FrameworkJars.versionTool,
      isolatedIvy,
      "publish",
      "--dev",
      "--local"
    )
    val descriptor = ivyHome.resolve(
      s"local/dev.marcel/marcel-framework_3/${versionOf("--dev")}/ivys/ivy.xml"
    )
    assertEquals(publish()._1, 0)

    val (_, skipped) = publish()
    Files.delete(descriptor)
    val (status, republished) = publish()

    assert(skipped.contains("already in ivy-local"), skipped)
    assertEquals(status, 0, republished)
    assert(!republished.contains("already in ivy-local"), republished)
    assert(Files.exists(descriptor))
  }

  test("a release publication to ivy-local is refused") {
    val (status, message) = FrameworkJars.runVersionTool("publish", "--release", "--local")

    assertNotEquals(status, 0)
    assert(message.contains("usage"), message)
  }
