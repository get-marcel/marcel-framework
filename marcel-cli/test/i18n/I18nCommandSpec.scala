package marcel.cli.i18n

import cats.data.NonEmptyList
import io.circe.syntax.*
import marcel.cli.commands.{I18nCommand, I18nScope}
import marcel.cli.contract.ContractFixtures
import marcel.cli.dev.*
import marcel.cli.report.*
import marcel.cli.workspace.*
import marcel.i18n.*
import munit.FunSuite

import java.nio.file.{Files, Path}
import java.util.jar.{JarEntry, JarOutputStream}
import javax.tools.ToolProvider
import scala.util.Using

final class I18nCommandSpec extends FunSuite:
  import ContractFixtures.*

  private val copy = AppCopy(
    NonEmptyList.one(Locale.PtBr),
    CopyCatalog
      .of(List(CopyEntry.Text("signIn", "Sign in", None, Nil)))
      .fold(problems => fail(problems.map(_.render).mkString), identity)
  )

  private def running(outcome: DevOutcome)(use: (WorkspaceLayout, DevDirectory) => Unit): Unit =
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-i18n-command"))
    val dev = DevDirectory(workspace)
    val held = dev.lock().getOrElse(fail("the lock is free"))
    val sources = SourceSnapshot.read(workspace).fingerprint
    dev.writeState(DevState("http://localhost:8080/", "log", sources, None, outcome))
    try use(workspace, dev)
    finally held.channel().close()

  private def jarPrinting(jar: Path, document: String): Unit =
    val folder = Files.createTempDirectory("marcel-older-printer")
    val source = Files.writeString(
      folder.resolve("CopyCatalogPrinter.java"),
      s"""package marcel.i18n;
         |public class CopyCatalogPrinter {
         |  public static void main(String[] args) { System.out.println(${document.asJson}); }
         |}
         |""".stripMargin
    )
    val compiled =
      ToolProvider.getSystemJavaCompiler
        .run(null, null, null, "-d", folder.toString, source.toString)
    assertEquals(compiled, 0)
    val entry = "marcel/i18n/CopyCatalogPrinter.class"
    Using.resource(JarOutputStream(Files.newOutputStream(jar))) { output =>
      output.putNextEntry(JarEntry(entry))
      output.write(Files.readAllBytes(folder.resolve(entry)))
      output.closeEntry()
    }

  test("a contract-only check answers for the contract it read") {
    val repository = Path.of(".").toAbsolutePath.normalize
    val raw = Files.readString(
      repository.resolve("marcel-cli/test/fixtures/pending-scaffold/reference.use-cases.json")
    )
    val report = I18nCommand.run(workspaceWith(Some(raw)), I18nMode.Check, I18nScope.ContractOnly)
    assertEquals(report.contractHash, Some(ContractHash.of(raw)))
  }

  test("with no artifact, sync works on the app that marcel dev runs") {
    running(DevOutcome.Ready(TranslationProblems.Findings(Nil))) { (workspace, dev) =>
      dev.writeAppCopy(copy)
      val report = I18nCommand.run(workspace, I18nMode.Sync, I18nScope.RunningApp)
      assertEquals(report.changes.map(_.path), List(WorkspaceLayout.appCatalogFile(Locale.PtBr)))
      assertEquals(report.exitCode, 2)
    }
  }

  test("a running app whose texts or build failed is a tool error that says so") {
    running(DevOutcome.Ready(TranslationProblems.TextsUnreadable("`app.Copy` threw"))) {
      (workspace, _) =>
        val report = I18nCommand.run(workspace, I18nMode.Sync, I18nScope.RunningApp)
        assertEquals(report.status, ReportStatus.ToolError)
        assertEquals(report.issues.map(_.message), List("`app.Copy` threw"))
    }
    val problem = DevProblem(DevStep.CompileServer, "[error] jvm/A.scala:1:1")
    running(DevOutcome.Failed(NonEmptyList.one(problem))) { (workspace, _) =>
      val report = I18nCommand.run(workspace, I18nMode.Check, I18nScope.RunningApp)
      assertEquals(report.status, ReportStatus.ToolError)
      assert(report.issues.head.message.contains("jvm/A.scala:1:1"), report.issues)
    }
  }

  test("a packaged app that cannot be read is a finding on that file") {
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-i18n-command"))
    val jar = workspace.resolve("missing.jar")
    val report = I18nCommand.run(workspace, I18nMode.Check, I18nScope.PackagedApp(jar))
    assertEquals(report.issues.map(_.path), List(jar.toString))
    assertEquals(report.exitCode, 2)
  }

  test("an app packaged with an older Marcel is told to be packaged again") {
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-i18n-command"))
    val jar = workspace.resolve("app.jar")
    jarPrinting(jar, """{"protocolVersion":1,"definitions":[]}""")
    val report = I18nCommand.run(workspace, I18nMode.Check, I18nScope.PackagedApp(jar))
    assertEquals(
      report.issues.map(_.hint),
      List(
        Some(
          "Another version of Marcel packaged this app. Package it again, then pass the new jar."
        )
      )
    )
  }
