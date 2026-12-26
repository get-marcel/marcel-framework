package marcel.cli.workspace

import marcel.cli.report.*
import munit.FunSuite

import java.nio.charset.StandardCharsets
import java.nio.file.attribute.PosixFilePermissions
import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*
import scala.util.Using

/** Shares the breaker manifest fixture with the manifest's writer. */
class AdversarialSuiteCheckSpec extends FunSuite:

  private val fixture: Path =
    Path.of(".").toAbsolutePath.normalize.resolve("marcel-cli/test/fixtures/breaker-manifest")

  private def freshWorkspace(): WorkspaceLayout =
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-adversarial-suite"))
    Using.resource(Files.walk(fixture)) { entries =>
      entries.iterator.asScala.foreach { source =>
        val target = workspace.resolve(fixture.relativize(source).toString)
        if Files.isDirectory(source) then Files.createDirectories(target)
        else
          Files.createDirectories(target.getParent)
          Files.copy(source, target)
          ()
      }
    }
    workspace

  private def write(workspace: WorkspaceLayout, relativePath: String, contents: String): Unit =
    val file = workspace.resolve(relativePath)
    Files.createDirectories(file.getParent)
    Files.writeString(file, contents, StandardCharsets.UTF_8)
    ()

  test("the shared fixture is attested exactly as the breaker handed it off") {
    assertEquals(AdversarialSuiteCheck.inspect(freshWorkspace()), Nil)
  }

  test("a workspace whose breaker never ran is not checked at all") {
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-adversarial-suite"))
    write(workspace, "test/adversarial/MineSpec.scala", "class MineSpec\n")

    assertEquals(AdversarialSuiteCheck.inspect(workspace), Nil)
  }

  test("a rewritten adversarial test is a blocking error naming the file and both hashes") {
    val workspace = freshWorkspace()
    write(workspace, "test/adversarial/RefundWindowSpec.scala", "class RefundWindowSpec\n")

    val issues = AdversarialSuiteCheck.inspect(workspace)

    assertEquals(issues.map(_.code), List(AdversarialSuiteCheck.Code))
    assertEquals(issues.head.path, "test/adversarial/RefundWindowSpec.scala")
    assertEquals(issues.head.severity, Severity.Error)
    assert(issues.head.expected.isDefined, issues.head.toString)
    assert(issues.head.actual != issues.head.expected, issues.head.toString)
    assert(issues.head.hint.exists(_.contains("not yours to change")), issues.head.toString)
  }

  test("a deleted adversarial test is reported, one issue per path") {
    val workspace = freshWorkspace()
    Files.delete(workspace.resolve("test/adversarial/nested/OwnershipSpec.scala"))
    Files.delete(workspace.resolve("test-js/adversarial/CheckoutPageSpec.scala"))

    val issues = AdversarialSuiteCheck.inspect(workspace)

    assertEquals(
      issues.map(_.path).sorted,
      List(
        "test-js/adversarial/CheckoutPageSpec.scala",
        "test/adversarial/nested/OwnershipSpec.scala"
      )
    )
    assert(issues.forall(_.message.contains("gone")), issues.toString)
  }

  test("a test the coder ADDED under a frozen directory is a modification too") {
    val workspace = freshWorkspace()
    write(workspace, "test/adversarial/nested/ConvenientSpec.scala", "class ConvenientSpec\n")

    val issues = AdversarialSuiteCheck.inspect(workspace)

    assertEquals(issues.map(_.path), List("test/adversarial/nested/ConvenientSpec.scala"))
    assert(issues.head.message.contains("never wrote it"), issues.head.toString)
  }

  test("a frozen directory replaced by a link is reported as a modification") {
    val workspace = freshWorkspace()
    val frozen = workspace.resolve("test-js/adversarial")
    val elsewhere = Files.createDirectories(workspace.resolve("elsewhere"))
    Files.delete(frozen.resolve("CheckoutPageSpec.scala"))
    Files.delete(frozen)
    Files.createSymbolicLink(frozen, elsewhere)

    val issues = AdversarialSuiteCheck.inspect(workspace)

    assert(
      issues.exists(issue =>
        issue.path == "test-js/adversarial" && issue.message.contains("no longer a directory")
      ),
      issues.toString
    )
  }

  test("a manifest that is not an object of path to sha256 blocks on its own") {
    val workspace = freshWorkspace()
    write(
      workspace,
      ".studio/breaker-manifest.json",
      "[\"test/adversarial/RefundWindowSpec.scala\"]"
    )

    val issues = AdversarialSuiteCheck.inspect(workspace)

    assertEquals(issues.map(_.path), List(".studio/breaker-manifest.json"))
    assertEquals(issues.head.code, AdversarialSuiteCheck.Code)
  }

  test("a manifest attesting a path outside the frozen directories is refused") {
    val workspace = freshWorkspace()
    write(workspace, ".studio/breaker-manifest.json", "{\"jvm/App.scala\": \"" + "a" * 64 + "\"}")

    val issues = AdversarialSuiteCheck.inspect(workspace)

    assert(
      issues.exists(issue => issue.path == "jvm/App.scala" && issue.message.contains("outside")),
      issues.toString
    )
  }

  test("a manifest value that is not a lowercase hex sha256 is a malformed manifest") {
    val workspace = freshWorkspace()
    write(
      workspace,
      ".studio/breaker-manifest.json",
      "{\"test/adversarial/RefundWindowSpec.scala\": \"C2CCE895\"}"
    )

    val issues = AdversarialSuiteCheck.inspect(workspace)

    assertEquals(issues.map(_.path), List(".studio/breaker-manifest.json"))
    assert(issues.head.message.contains("lowercase hex sha256"), issues.head.toString)
  }

  test("multiple invalid hashes report the first path in manifest order") {
    val workspace = freshWorkspace()
    write(
      workspace,
      ".studio/breaker-manifest.json",
      """{
        |  "first": "invalid-first",
        |  "second": "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa",
        |  "third": "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb",
        |  "fourth": "cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc",
        |  "fifth": "dddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddd",
        |  "sixth": "eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee",
        |  "seventh": "invalid-seventh"
        |}""".stripMargin
    )

    val issues = AdversarialSuiteCheck.inspect(workspace)

    assertEquals(issues.map(_.path), List(".studio/breaker-manifest.json"))
    assert(issues.head.message.contains("'first'"), issues.head.toString)
  }

  test("a frozen directory this process cannot list is reported, not thrown") {
    val workspace = freshWorkspace()
    val frozen = workspace.resolve("test-js/adversarial")
    Files.setPosixFilePermissions(frozen, java.util.Set.of())
    try
      assume(
        !Files.isReadable(frozen),
        "the test process can read a 000 directory (running as root)"
      )
      val issues = AdversarialSuiteCheck.inspect(workspace)

      assert(
        issues.exists(issue =>
          issue.path == "test-js/adversarial" && issue.message.contains("cannot be listed")
        ),
        issues.toString
      )
    finally Files.setPosixFilePermissions(frozen, PosixFilePermissions.fromString("rwx------"))
  }

  test("a blocking suite issue turns a clean report into a non-zero exit") {
    val clean = ContractReport(status = ReportStatus.Clean)

    val escalated = clean.withIssues(
      List(Diagnostic(AdversarialSuiteCheck.Code, "test/adversarial/A.scala", "changed"))
    )

    assertEquals(escalated.status, ReportStatus.Conflict)
    assertEquals(escalated.exitCode, 2)
    assertEquals(clean.withIssues(Nil), clean)
  }

  test("an invalid contract keeps its status when the suite is reported on top of it") {
    val invalid = ContractReport(status = ReportStatus.InvalidContract)

    val escalated = invalid.withIssues(
      List(Diagnostic(AdversarialSuiteCheck.Code, "test/adversarial/A.scala", "changed"))
    )

    assertEquals(escalated.status, ReportStatus.InvalidContract)
    assertEquals(escalated.exitCode, 2)
  }

  test("a compile error keeps its status when the suite is reported on top of it") {
    val failed = ContractReport(status = ReportStatus.CompileError)

    val escalated = failed.withIssues(
      List(Diagnostic(AdversarialSuiteCheck.Code, "test/adversarial/A.scala", "changed"))
    )

    assertEquals(escalated.status, ReportStatus.CompileError)
    assertEquals(escalated.issues.map(_.code), List(AdversarialSuiteCheck.Code))
  }
