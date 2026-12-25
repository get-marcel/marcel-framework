package marcel.cli.scaffold

import cats.data.NonEmptyList
import marcel.cli.contract.*
import marcel.cli.contract.model.*
import marcel.cli.report.*
import marcel.cli.workspace.*
import munit.FunSuite

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, StandardCopyOption}
import scala.concurrent.duration.*

final class ScaffolderOwnedFileFormatSpec extends FunSuite:
  override val munitTimeout: Duration = 5.minutes

  private val booking = Entity(
    "booking",
    "Booking",
    "Booking",
    "A booked slot.",
    visibility = Visibility.Authenticated
  )

  private val cancellation = Entity(
    "booking-cancellation",
    "Cancellation",
    "BookingCancellation",
    "A cancellation fact.",
    fields = List(
      Field(
        "cancelledById",
        "Cancelled by",
        ValueShape.Reference("user"),
        referenceSemantics = Some(ReferenceSemantics.Identity())
      )
    ),
    ownership = Some(Ownership("cancelledById")),
    recordKind = RecordKind.ImmutableRecord,
    visibility = Visibility.Authenticated
  )

  private val publicCancellation = UseCase.Command(
    "cancel-booking",
    "Cancel booking",
    "CancelBookingCommand",
    effects = NonEmptyList.of(Effect.Create("booking-cancellation")),
    access = Access.Public
  )

  private val longTitleRule = Rule(
    "title-length",
    "Title length",
    None,
    List(publicCancellation.id),
    RuleSeverity.Blocking,
    NonEmptyList.of(
      Enforcement.Validation(
        "TASK_TITLE_MUST_NOT_BE_EMPTY_AND_MUST_BE_SHORTER_THAN_THE_MAXIMUM_ALLOWED_LENGTH"
      )
    )
  )

  private val contract = ContractFixtures.loadedContract(
    ContractFixtures.initializedDocument.copy(
      model = ContractModel(entities = List(booking, cancellation)),
      domains = List(
        Domain("main", None, None, List(publicCancellation), List(longTitleRule), Nil)
      )
    )
  )

  private val workspaceFixture =
    FunFixture[WorkspaceLayout](
      setup = _ => createWorkspace(),
      teardown = workspace => deleteTree(workspace.root)
    )

  private val canonicalHeader =
    "// Generated from .studio/app-contract.json by marcel app scaffold. Do not edit.\n"

  private val legacyPathHeader =
    "// Generated from .studio/use-cases.json by marcel app scaffold. Do not edit.\n"

  test("content turns scalafmt off before the generated body") {
    assertEquals(
      ScaffolderOwnedFile.content("package app\n"),
      s"$canonicalHeader// format: off\npackage app\n"
    )
  }

  workspaceFixture.test("verify accepts files written before the header turned scalafmt off") {
    workspace =>
      writeFile(workspace, "shared/ContractPolicies.scala", canonicalHeader + policiesBody)
      writeFile(workspace, "shared/RuleErrors.scala", canonicalHeader + ruleErrorsBody)

      assertEquals(ManagedContractPolicies.file.staleDiagnostics(workspace, contract), Nil)
      assertEquals(ManagedRuleErrors.file.staleDiagnostics(workspace, contract), Nil)
  }

  workspaceFixture.test("verify accepts files generated from the legacy AppContract path") {
    workspace =>
      writeFile(
        workspace,
        "shared/ContractPolicies.scala",
        s"$legacyPathHeader// format: off\n$policiesBody"
      )
      writeFile(workspace, "shared/RuleErrors.scala", legacyPathHeader + ruleErrorsBody)

      assertEquals(ManagedContractPolicies.file.staleDiagnostics(workspace, contract), Nil)
      assertEquals(ManagedRuleErrors.file.staleDiagnostics(workspace, contract), Nil)
  }

  workspaceFixture.test("scaffold rewrites a legacy file with the current header") { workspace =>
    writeFile(workspace, "shared/ContractPolicies.scala", legacyPathHeader + policiesBody)

    assertEquals(
      ManagedContractPolicies.file.refresh(workspace, contract).map(_.path),
      List("shared/ContractPolicies.scala")
    )
    assertEquals(
      read(workspace.resolve("shared/ContractPolicies.scala")),
      ScaffolderOwnedFile.content(policiesBody)
    )
  }

  private val managerRole = Role("manager", "Manager", "manager", "Runs the team.")

  private val accessContract = ContractFixtures.loadedContract(
    ContractFixtures.initializedDocument.copy(
      model = ContractModel(roles = List(managerRole)),
      accessPolicy = Some(
        AccessPolicyDeclaration(
          EntryPolicyDeclaration.InviteOnly,
          Nil,
          builderRoles = List("manager")
        )
      )
    )
  )

  private val accessPath = "shared/ContractAccess.scala"

  workspaceFixture.test("a stale access file is made compilable before the scaffold") { workspace =>
    writeFile(
      workspace,
      accessPath,
      ScaffolderOwnedFile.content("val gone = AppAccess.AppScope.RemovedRole\n")
    )

    assertEquals(
      ManagedContractAccess.file.prepareForCompile(workspace, accessContract).map(_.path),
      List(accessPath)
    )
    assertEquals(
      read(workspace.resolve(accessPath)),
      ScaffolderOwnedFile.content(ManagedContractAccess.renderBody(ContractFixtures.emptyContract))
    )
    assertEquals(
      ManagedContractAccess.file.refreshAfterScaffold(workspace, accessContract).map(_.path),
      List(accessPath)
    )
    assertEquals(
      read(workspace.resolve(accessPath)),
      ScaffolderOwnedFile.content(ManagedContractAccess.renderBody(accessContract))
    )
  }

  workspaceFixture.test("a fresh access file is left alone before the scaffold") { workspace =>
    ManagedContractAccess.file.refreshAfterScaffold(workspace, accessContract): Unit
    val fresh = read(workspace.resolve(accessPath))

    assertEquals(ManagedContractAccess.file.prepareForCompile(workspace, accessContract), Nil)
    assertEquals(read(workspace.resolve(accessPath)), fresh)
  }

  workspaceFixture.test("verify reports a file whose body differs from the contract") { workspace =>
    writeFile(workspace, "shared/ContractPolicies.scala", legacyPathHeader + "package app\n")
    writeFile(workspace, "shared/RuleErrors.scala", ScaffolderOwnedFile.content("package app\n"))

    assertEquals(
      ManagedContractPolicies.file.staleDiagnostics(workspace, contract).map(_.code),
      List(DriftCode.ContractPoliciesOutOfSync)
    )
    assertEquals(
      ManagedRuleErrors.file.staleDiagnostics(workspace, contract).map(_.code),
      List(DriftCode.RuleErrorsOutOfSync)
    )
  }

  workspaceFixture.test("before compiling, a missing access file gets the roleless form") {
    workspace =>
      assertEquals(
        ScaffolderOwnedFiles.prepareForCompile(workspace, contract).map(_.path),
        List("shared/ContractPolicies.scala", "shared/RuleErrors.scala", accessPath)
      )
      assertEquals(
        read(workspace.resolve(accessPath)),
        ScaffolderOwnedFile.content(
          ManagedContractAccess.renderBody(ContractFixtures.emptyContract)
        )
      )
  }

  workspaceFixture.test(
    "scala-cli fmt with the skeleton's config leaves scaffolder-owned files fresh"
  ) { workspace =>
    Files.copy(
      Path.of("framework/.skeleton/.scalafmt.conf").toAbsolutePath,
      workspace.resolve(".scalafmt.conf"),
      StandardCopyOption.REPLACE_EXISTING
    ): Unit
    ScaffolderOwnedFiles.prepareForCompile(workspace, contract): Unit
    ScaffolderOwnedFiles.refreshAfterScaffold(workspace, contract): Unit
    val unprotectedBodies = Map(
      "shared/UnprotectedPolicies.scala" -> policiesBody,
      "shared/UnprotectedRuleErrors.scala" -> ruleErrorsBody
    )
    unprotectedBodies.foreach((relativePath, body) => writeFile(workspace, relativePath, body))

    formatWorkspace(workspace.root)

    unprotectedBodies.foreach((relativePath, body) =>
      assertNotEquals(read(workspace.resolve(relativePath)), body, s"$relativePath kept by fmt")
    )
    assertEquals(ScaffolderOwnedFiles.staleDiagnostics(workspace, contract), Nil)
  }

  private def policiesBody: String = ManagedContractPolicies.renderBody(contract)

  private def ruleErrorsBody: String = ManagedRuleErrors.renderBody(contract)

  private def formatWorkspace(root: Path): Unit =
    val scalafmtLauncher = Path.of("framework/scripts/scalafmt-jvm.sh").toAbsolutePath.toString
    val process = ProcessBuilder("scala-cli", "fmt", ".", "--scalafmt-launcher", scalafmtLauncher)
      .directory(root.toFile)
      .redirectErrorStream(true)
      .start()
    val output = String(process.getInputStream.readAllBytes(), StandardCharsets.UTF_8)
    assertEquals(process.waitFor(), 0, output)

  private def createWorkspace(): WorkspaceLayout =
    val workspace = WorkspaceLayout(Files.createTempDirectory("scaffolder-owned-file"))
    Files.createDirectories(workspace.resolve("shared")): Unit
    workspace

  private def writeFile(workspace: WorkspaceLayout, relativePath: String, content: String): Unit =
    Files.writeString(workspace.resolve(relativePath), content, StandardCharsets.UTF_8): Unit

  private def read(path: Path): String = Files.readString(path, StandardCharsets.UTF_8)

  private def deleteTree(root: Path): Unit =
    val stream = Files.walk(root)
    try
      stream.toArray
        .map(_.asInstanceOf[Path])
        .sortBy(_.getNameCount)
        .reverse
        .foreach(path => Files.deleteIfExists(path): Unit)
    finally stream.close()
