package marcel.cli.inspection

import marcel.cli.commands.AppSnapshotCommand
import marcel.cli.compile.*
import marcel.cli.contract.model.*
import marcel.cli.inspection.tasty.*
import marcel.cli.report.*
import marcel.cli.workspace.*

import cats.data.NonEmptyList
import munit.FunSuite

import java.nio.file.{Files, Path}
import scala.concurrent.duration.*
import scala.quoted.Quotes
import scala.tasty.inspector.{Inspector, Tasty}

class AppInspectionSpec extends FunSuite:
  override val munitTimeout: Duration = 5.minutes

  private val inspectorScala = scala.util.Properties.versionNumberString

  private def leftoverDestinations(root: WorkspaceLayout): List[Path] =
    val destinations = root.resolve(".scala-build/marcel-contract")
    if !Files.isDirectory(destinations) then Nil
    else
      val stream = Files.list(destinations)
      try stream.toArray.toList.map(_.asInstanceOf[Path])
      finally stream.close()

  private final class ThrowingPass extends Inspector:
    def inspect(using quotes: Quotes)(tastys: List[Tasty[quotes.type]]): Unit =
      throw IllegalStateException("pass exploded")

  private final class CountingPass extends Inspector:
    val tastyCounts = scala.collection.mutable.ListBuffer.empty[Int]
    def inspect(using quotes: Quotes)(tastys: List[Tasty[quotes.type]]): Unit =
      tastyCounts += tastys.size

  test("scalaCompatibility accepts the inspector's major.minor line and a missing directive") {
    assertEquals(AppInspection.scalaCompatibility("//> using scala 3.8.1\n", "3.8.3"), Right(()))
    assertEquals(AppInspection.scalaCompatibility("//> using jvm 25\n", "3.8.3"), Right(()))
  }

  test("scalaCompatibility names both versions when the lines differ") {
    val expected: Either[InspectionFailure.InspectorIncompatible, Unit] =
      Left(InspectionFailure.InspectorIncompatible("3.7.2", "3.8.3"))
    assertEquals(
      AppInspection.scalaCompatibility("//> using jvm 25\n//> using scala \"3.7.2\"\n", "3.8.3"),
      expected
    )
  }

  test("compileFailure maps rejected sources to a compile error, a launch failure to a tool one") {
    assertEquals(
      AppInspection.compileFailure(Platform.Jvm, ScalaCliCompiler.Failure.SourcesRejected("log")),
      InspectionFailure.AppDoesNotCompile(Platform.Jvm, "log")
    )
    assertEquals(
      AppInspection.compileFailure(
        Platform.Jvm,
        ScalaCliCompiler.Failure.DestinationUnavailable("cannot create dir")
      ),
      InspectionFailure.ToolFailed(InspectionStage.Compilation(Platform.Jvm), "cannot create dir")
    )
    val launch = AppInspection.compileFailure(
      Platform.ScalaJs,
      ScalaCliCompiler.Failure.CompilerUnavailable("failed to invoke scala-cli: no such file")
    )
    assertEquals(
      launch,
      InspectionFailure.ToolFailed(
        InspectionStage.Compilation(Platform.ScalaJs),
        "failed to invoke scala-cli: no such file"
      )
    )
    val report = launch.report(InspectingCommand.Contract)
    assertEquals(report.exitCode, 4)
    assertEquals(
      report.issues.map(_.message),
      List("scala-js compilation could not run: failed to invoke scala-cli: no such file")
    )
  }

  test("a compile failure reports under the command's code with the compiler log") {
    val report = InspectionFailure
      .AppDoesNotCompile(Platform.ScalaJs, "boom")
      .report(InspectingCommand.ApiCard)
    assertEquals(report.status, ReportStatus.CompileError)
    assertEquals(report.exitCode, 3)
    assertEquals(
      report.issues.map(issue => (issue.code, issue.path, issue.message)),
      List((InspectionCode.ApiCardCompileFailed, "scala-js", "scala-js compilation failed"))
    )
    assertEquals(report.compilerOutput, Some("boom"))
  }

  test("an incompatible inspector and a failed TASTy step are tool errors naming the step") {
    val incompatible =
      InspectionFailure.InspectorIncompatible("3.7.0", "3.8.3").report(InspectingCommand.ApiCard)
    assertEquals(incompatible.exitCode, 4)
    assert(
      incompatible.issues.exists(_.message.contains("incompatible with the TASTy inspector 3.8.3")),
      clues(incompatible)
    )
    val reading = InspectionFailure
      .ToolFailed(InspectionStage.TastyReading(Platform.Jvm), "the TASTy inspector reported errors")
      .report(InspectingCommand.Contract)
    assertEquals(reading.status, ReportStatus.ToolError)
    assertEquals(
      reading.issues.map(_.message),
      List("jvm TASTy reading failed: the TASTy inspector reported errors")
    )
    val pass = InspectionFailure
      .ToolFailed(InspectionStage.Pass(Platform.Jvm, InspectionPass.EffectBoundary), "boom")
      .report(InspectingCommand.Contract)
    assertEquals(
      pass.issues.map(_.message),
      List("EffectBoundary inspection of jvm TASTy failed: boom")
    )
  }

  test("a pass that throws crashes only its own outcome, after a successful read") {
    val root = AppWorkspace.fixture("marcel-inspection-throwing-pass", Platform.Jvm)(
      "shared/App.scala" -> "package app\n\nobject Probe\n"
    )
    val throwing =
      AppInspection.GuardedPass(Platform.Jvm, InspectionPass.EffectBoundary, ThrowingPass())
    val counting =
      AppInspection.GuardedPass(Platform.Jvm, InspectionPass.ContractInventory, CountingPass())
    assertEquals(AppInspection.read(root, Platform.Jvm, List(throwing, counting)), Right(()))
    val crashed: PassOutcome[Unit] = Left(
      InspectionFailure.ToolFailed(
        InspectionStage.Pass(Platform.Jvm, InspectionPass.EffectBoundary),
        "java.lang.IllegalStateException: pass exploded"
      )
    )
    assertEquals(throwing.outcome(()), crashed)
    assert(counting.outcome(counting.pass.tastyCounts.toList).exists(_.nonEmpty))
    assertEquals(leftoverDestinations(root), Nil)
  }

  test("a result that throws while being assembled is that pass's crash") {
    val guarded =
      AppInspection.GuardedPass(Platform.Jvm, InspectionPass.ContractInventory, CountingPass())
    val crashed: PassOutcome[Int] = Left(
      InspectionFailure.ToolFailed(
        InspectionStage.Pass(Platform.Jvm, InspectionPass.ContractInventory),
        "java.lang.IllegalStateException: assembly exploded"
      )
    )
    assertEquals(guarded.outcome[Int](throw IllegalStateException("assembly exploded")), crashed)
    assertEquals(guarded.outcome(1), Right(1))
  }

  test("a call the inspector cannot decode fails its pass with the faults, not an app issue") {
    val guarded =
      AppInspection.GuardedPass(Platform.Jvm, InspectionPass.ContractInventory, CountingPass())
    val faults = NonEmptyList.of(
      InspectorFault(
        CallDecodeError.NotDeclared(FrameworkTypes.AtBuilderKey),
        SourceLocation("shared/Rules.scala", 4)
      ),
      InspectorFault(
        CallDecodeError.Omitted(FrameworkTypes.shiftDuration(TemporalDirection.Before)),
        SourceLocation("shared/Rules.scala", 9)
      )
    )
    val expected: Either[InspectionFailure, Int] = Left(
      InspectionFailure.UndecodableCalls(Platform.Jvm, InspectionPass.ContractInventory, faults)
    )
    assertEquals(guarded.decoded[Int](Left(faults)), expected)
    assertEquals(guarded.decoded[Int](Right(1)), Right(1))
  }

  test("undecodable calls report as a tool error naming each parameter and call site") {
    val failure = InspectionFailure.UndecodableCalls(
      Platform.Jvm,
      InspectionPass.ContractInventory,
      NonEmptyList.of(
        InspectorFault(
          CallDecodeError.NotDeclared(FrameworkTypes.AtBuilderKey),
          SourceLocation("shared/Rules.scala", 4)
        ),
        InspectorFault(
          CallDecodeError.Omitted(FrameworkTypes.shiftDuration(TemporalDirection.Before)),
          SourceLocation("shared/Rules.scala", 9)
        ),
        InspectorFault(
          CallDecodeError.NotSupplied(FrameworkTypes.stepDuration(TemporalDirection.Before)),
          SourceLocation("shared/Rules.scala", 12)
        )
      )
    )
    val report = failure.report(InspectingCommand.Contract)
    assertEquals(report.exitCode, 4)
    assertEquals(
      report.issues.map(_.message),
      List(
        "ContractInventory inspection of jvm TASTy failed: the inspector cannot read " +
          "'key' of marcel.rules.AtBuilder.apply at shared/Rules.scala:4: " +
          "the method declares no such parameter, " +
          "so the inspector may not match the framework the app compiles against; " +
          "'d' of marcel.rules.TemporalRuleBuilder.minus at shared/Rules.scala:9: " +
          "the argument is a default the inspector does not read; " +
          "'d' of marcel.rules.Step.before at shared/Rules.scala:12: " +
          "the call supplies no argument for it"
      )
    )
  }

  test("an unreadable project.scala is a version-check tool error") {
    val root = AppWorkspace.fixture("marcel-inspection-unreadable-project", Platform.Jvm)()
    Files.write(root.resolve("project.scala"), Array[Byte](0xc3.toByte, 0x28))
    AppInspection.inspect(root) match
      case Left(InspectionFailure.ToolFailed(InspectionStage.VersionCheck, _)) => ()
      case other => fail(s"expected a version-check tool error, got $other")
  }

  test("an app on another Scala line fails before compiling, as a tool error") {
    val root = AppWorkspace.fixture("marcel-inspection-version", Platform.Jvm)()
    AppWorkspace.write(root, "project.scala", "//> using scala 3.7.0\n")
    assertEquals(
      AppInspection.inspect(root),
      Left(InspectionFailure.InspectorIncompatible("3.7.0", inspectorScala))
    )
    assertEquals(AppSnapshotCommand.run(root).left.map(_.exitCode), Left(4))
    assertEquals(leftoverDestinations(root), Nil)
  }

  test("a workspace without shared sources does not compile and leaves nothing behind") {
    val root = WorkspaceLayout(Files.createTempDirectory("marcel-inspection-no-shared"))
    assertEquals(
      AppInspection.inspectJvm(root),
      Left(
        InspectionFailure.AppDoesNotCompile(Platform.Jvm, "shared source directory not found")
      )
    )
    assertEquals(leftoverDestinations(root), Nil)
  }

  test("a compile failure carries the log without escape sequences and cleans up") {
    val root = AppWorkspace.fixture("marcel-inspection-broken", Platform.Jvm)(
      "shared/Broken.scala" -> "package app\n\nval broken: Int = \"s\"\n"
    )
    AppInspection.inspect(root) match
      case Left(InspectionFailure.AppDoesNotCompile(Platform.Jvm, log)) =>
        assert(log.contains("Broken.scala"), log)
        assert(!log.contains("\u001b"), log)
      case other => fail(s"expected a jvm compile failure, got $other")
    assertEquals(leftoverDestinations(root), Nil)
  }

  test("each source root is read once, from the build that owns it, leaving nothing behind") {
    val root = AppWorkspace.fixture("marcel-inspection-both", Platform.ScalaJs)(
      "shared/App.scala" -> "package app\n\ncase class SharedRow(id: Long)\n",
      "jvm/Server.scala" -> "package app\n\ncase class ServerRow(id: Long)\n",
      "js/Client.scala" -> "package app\n\ncase class ClientRow(label: String)\n"
    )
    AppInspection.inspect(root) match
      case Right(InspectedApp(Right(contract), rules)) =>
        assertEquals(
          contract.products.map(product => product.ref -> product.source.file).sorted,
          List(
            "ClientRow" -> "js/Client.scala",
            "ServerRow" -> "jvm/Server.scala",
            "SharedRow" -> "shared/App.scala"
          )
        )
        assertEquals(rules, RuleFindings(Right(Nil), Right(Nil), Right(Nil), Right(Nil)))
      case other => fail(s"expected one combined snapshot, got $other")
    assertEquals(leftoverDestinations(root), Nil)
  }

  test("a contract surface declared outside shared/ blocks the snapshot, naming its file") {
    val root = AppWorkspace.fixture("marcel-inspection-misplaced", Platform.ScalaJs)(
      "shared/App.scala" -> "package app\n\nenum Status:\n  case Open, Closed\n",
      "js/Tabs.scala" -> "package app\n\nenum Tab:\n  case Home, Settings\n"
    )
    AppInspection.inspect(root) match
      case Right(InspectedApp(Left(issues), _)) =>
        assertEquals(
          issues.toList.map(issue => (issue.code, issue.path)),
          List(InspectionCode.ContractSurfaceOutsideShared -> "js/Tabs.scala")
        )
        assert(issues.head.message.contains("enum Tab"), issues.head.message)
      case other => fail(s"expected the misplaced enum, got $other")
  }

  private def blockingIssues(root: WorkspaceLayout): List[(DiagnosticCode, String, String)] =
    AppInspection.inspect(root) match
      case Right(InspectedApp(Left(issues), _)) =>
        issues.toList.map(issue => (issue.code, issue.path, issue.message))
      case other => fail(s"expected blocking inspection findings, got $other")

  private val syncCommandSource =
    """package app

import marcel.core.CommandSpec

object SyncCommand extends CommandSpec[Any, Any, SyncArgs, Any]
"""

  test("an operation is placed by its spec object, not by its arguments' class") {
    val root = AppWorkspace.fixture("marcel-inspection-jvm-spec", Platform.ScalaJs)(
      "shared/specs.scala" -> AppWorkspace.specStub,
      "shared/Sync.scala" -> "package app\n\ncase class SyncArgs(id: Long)\n",
      "jvm/SyncCommand.scala" -> syncCommandSource
    )
    assertEquals(
      blockingIssues(root),
      List(
        (
          InspectionCode.ContractSurfaceOutsideShared,
          "jvm/SyncCommand.scala",
          "operation SyncCommand is declared in jvm/SyncCommand.scala, outside shared/"
        )
      )
    )
  }

  test("a shared/ file one platform skips is reported against that file") {
    val root = AppWorkspace.fixture("marcel-inspection-one-platform", Platform.ScalaJs)(
      "shared/App.scala" -> "package app\n\nenum Status:\n  case Open, Closed\n",
      "shared/Region.scala" ->
        "//> using target.platform jvm\n\npackage app\n\nenum Region:\n  case North\n",
      "shared/Summaries.scala" ->
        "//> using target.platform scala-js\n\npackage app\n\ncase class TaskSummary(total: Long)\n"
    )
    assertEquals(
      blockingIssues(root),
      List(
        (
          InspectionCode.SharedSourceOnOnePlatform,
          "shared/Region.scala",
          "shared/Region.scala is compiled only by the jvm build (it declares Region)"
        ),
        (
          InspectionCode.SharedSourceOnOnePlatform,
          "shared/Summaries.scala",
          "shared/Summaries.scala is compiled only by the scala-js build (it declares TaskSummary)"
        )
      )
    )
  }
