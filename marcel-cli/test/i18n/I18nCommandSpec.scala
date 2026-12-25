package marcel.cli.i18n

import marcel.cli.commands.I18nCommand
import marcel.cli.contract.ContractFixtures
import marcel.cli.report.*
import marcel.cli.workspace.*
import munit.FunSuite

import java.nio.file.{Files, Path}

/** What `marcel i18n` wires around the engine. */
final class I18nCommandSpec extends FunSuite:
  import ContractFixtures.*

  test("check returns its report without building the translator transport") {
    val repository = Path.of(".").toAbsolutePath.normalize
    val raw = Files.readString(
      repository.resolve("marcel-cli/test/fixtures/pending-scaffold/reference.use-cases.json")
    )
    val workspace = workspaceWith(Some(raw))
    Files.copy(
      repository.resolve("framework/contract/app-contract-translation.schema.json"),
      workspace
        .resolve(WorkspaceLayout.StudioDirectory)
        .resolve("app-contract-translation.schema.json")
    ): Unit
    val report = I18nCommand.run(
      workspace,
      I18nOptions(I18nMode.Check, I18nScope.ContractOnly),
      () => fail("transport built")
    )
    assertEquals(report.contractHash, Some(ContractHash.of(raw)))
  }
