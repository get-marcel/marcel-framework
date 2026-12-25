package marcel.cli.commands

import cats.data.NonEmptyList
import marcel.cli.commands.ContractValidateCommand
import marcel.cli.contract.*
import marcel.cli.contract.model.*
import marcel.cli.inspection.rules.*
import marcel.cli.report.*
import marcel.cli.workspace.*
import munit.FunSuite

import java.nio.file.Files

/** What `marcel contract validate` adds to a rejected contract. */
final class ContractValidateCommandSpec extends FunSuite:
  import ContractFixtures.*

  test("validation and scaffolding reject a public-only authenticated entry point") {
    val privateCommand = UseCase.Command(
      "manage",
      "Manage",
      "ManageCommand",
      description = Some("Manages the app."),
      effects = NonEmptyList.one(Effect.EmitEvent("Managed")),
      access = Access.Authenticated
    )
    val document = initializedWithIdentity(IdentityMode.PublicOnly).copy(
      domains = List(Domain("main", None, None, List(privateCommand), Nil, Nil))
    )
    val workspace = workspaceWith(Some(json(document)))

    val validation = ContractValidateCommand.run(workspace)
    val scaffolding = AppScaffoldCommand.run(workspace)

    List(validation, scaffolding).foreach { report =>
      assertEquals(report.status, ReportStatus.InvalidContract)
      assertEquals(
        report.issues.map(issue => issue.code -> issue.path),
        List(ContractCode.PublicOnlyAccessForbidden -> "domains[0].cases[0].access")
      )
    }
    assertEquals(scaffolding.changes, Nil)
  }

  test(
    "an invalid contract reports its hash, its issues and the contract-free domain-write rule only"
  ) {
    val raw = json(dangling)
    val workspace = workspaceWith(Some(raw))
    Files.createDirectories(workspace.resolve("jvm/services"))
    Files.writeString(
      workspace.resolve("jvm/services/BookingService.scala"),
      "object BookingService\n"
    )
    Files.writeString(
      workspace.resolve("jvm/Handlers.scala"),
      "object Handlers:\n  val draft = Booking.create(args)\n"
    )
    val report = ContractValidateCommand.run(workspace)
    val codes = report.issues.map(_.code)
    assertEquals(report.status, ReportStatus.InvalidContract)
    assertEquals(report.contractHash, Some(ContractHash.of(raw)))
    assert(codes.contains(ContractCode.UnknownEntityRef), codes)
    assert(codes.contains(DomainWriteRule.Code), codes)
    assert(!codes.contains(DriftCode.ContractTestChecklist), codes)
  }

  test("an unreadable contract answers its own report before any contract-free check") {
    val workspace = workspaceWith(None)
    Files.write(
      workspace.resolve(WorkspaceLayout.StudioDirectory).resolve("structured-requirements.json"),
      Array(0xff.toByte, 0xfe.toByte)
    )
    val report = ContractValidateCommand.run(workspace)
    assertEquals(report.status, ReportStatus.InvalidContract)
    assertEquals(report.issues.map(_.code), List(ContractCode.ContractFileMissing))
  }
