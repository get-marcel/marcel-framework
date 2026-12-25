package marcel.cli

import marcel.cli.i18n.{I18nMode, I18nScope}
import marcel.cli.Main.Command
import marcel.cli.workspace.WorkspaceLayout
import munit.FunSuite

import java.nio.file.{Files, Path, Paths}

class MainArgumentsSpec extends FunSuite:

  private def parse(args: String*) = Main.Arguments.parse(args.toList)

  private val existingJar: Path =
    val file = Files.createTempFile("marcel-cli-args", ".jar")
    file.toFile.deleteOnExit()
    file

  private def jar = existingJar.toString

  private val defaultWorkspace = WorkspaceLayout(Paths.get("."))

  test("marcel i18n selects its mode by subcommand") {
    assertEquals(parse("i18n").left.toOption, Some("Unknown command."))
    assertEquals(
      parse("i18n", "--check", "--contract-only").left.toOption,
      Some("Unknown command.")
    )
    assertEquals(
      parse("i18n", "check", "--contract-only"),
      Right(
        Command.I18n(
          defaultWorkspace,
          isJson = false,
          I18nMode.Check,
          I18nScope.ContractOnly
        )
      )
    )
    assertEquals(
      parse("i18n", "translate", "--contract-only").map {
        case Command.I18n(_, _, mode, _) => mode
        case other => fail(s"expected an i18n command, got $other")
      },
      Right(I18nMode.Translate)
    )
    assertEquals(
      parse("i18n", "check", "--sync", "--contract-only").left.toOption,
      Some("Unknown option: --sync")
    )
  }

  test("marcel i18n requires exactly one scope") {
    assertEquals(
      parse("i18n", "check").left.toOption,
      Some("marcel i18n requires --jar PATH or --contract-only.")
    )
    assert(
      parse("i18n", "check", "--jar", jar, "--contract-only").left.toOption
        .exists(_.contains("not both"))
    )
    assert(
      parse("i18n", "check", "--contract-only", "--jar", jar).left.toOption
        .exists(_.contains("not both"))
    )
    assertEquals(
      parse("i18n", "check", "--jar", jar).map {
        case Command.I18n(_, _, _, scope) => scope
        case other => fail(s"expected an i18n command, got $other")
      },
      Right(I18nScope.Full(existingJar))
    )
  }

  test("--jar must name a file that is actually there") {
    assert(
      parse("i18n", "check", "--jar", "/definitely/not/here.jar").left.toOption
        .exists(_.contains("packaged app jar"))
    )
    val directory = Files.createTempDirectory("marcel-cli-args")
    directory.toFile.deleteOnExit()
    assert(
      parse("i18n", "check", "--jar", directory.toString).left.toOption
        .exists(_.contains("packaged app jar"))
    )
  }

  test("--jar needs a value, and never swallows the next flag") {
    assertEquals(parse("i18n", "check", "--jar").left.toOption, Some("--jar needs a path."))
    assertEquals(
      parse("i18n", "check", "--jar", "--json").left.toOption,
      Some("--jar needs a path.")
    )
  }

  test("--workspace never swallows the next flag") {
    assertEquals(
      parse("i18n", "check", "--workspace", "--json").left.toOption,
      Some("--workspace needs a path.")
    )
    assertEquals(
      parse("i18n", "translate", "--contract-only", "--workspace").left.toOption,
      Some("--workspace needs a path.")
    )
    assertEquals(
      parse("i18n", "translate", "--contract-only", "--workspace", "/tmp/app").map {
        case Command.I18n(workspace, _, _, _) => workspace
        case other => fail(s"expected an i18n command, got $other")
      },
      Right(WorkspaceLayout(Paths.get("/tmp/app")))
    )
  }

  test("every command is a group and a verb, and takes only its own flags") {
    val workspace = WorkspaceLayout(Paths.get("/tmp/app"))
    assertEquals(
      parse("contract", "validate", "--json", "--workspace", "/tmp/app"),
      Right(Command.ContractValidate(workspace, isJson = true))
    )
    assertEquals(parse("app", "scaffold"), Right(Command.AppScaffold(defaultWorkspace, false)))
    assertEquals(parse("app", "verify", "--json"), Right(Command.AppVerify(defaultWorkspace, true)))
    assertEquals(
      parse("app", "describe", "--json", "--workspace", "/tmp/app"),
      Right(Command.AppDescribe(workspace, isJson = true))
    )
    assertEquals(parse("app", "snapshot"), Right(Command.AppSnapshot(defaultWorkspace, false)))
    assertEquals(parse("app", "verify", "--check").left.toOption, Some("Unknown option: --check"))
    assertEquals(
      parse("app", "describe", "--jar", jar).left.toOption,
      Some("Unknown option: --jar")
    )
    assertEquals(
      parse("contract", "validate", "--contract-only").left.toOption,
      Some("Unknown option: --contract-only")
    )
    assertEquals(parse("app").left.toOption, Some("Unknown command."))
    assertEquals(parse("nonsense").left.toOption, Some("Unknown command."))
  }

  test("the old command names are gone") {
    List(
      List("validate-contract"),
      List("sync-contract"),
      List("sync-contract", "--check"),
      List("contract", "actual"),
      List("api-card")
    ).foreach(args => assertEquals(parse(args*).left.toOption, Some("Unknown command.")))
  }

  test("the workspace defaults to the current directory, absolute and normalized") {
    assertEquals(
      parse("contract", "validate").map {
        case Command.ContractValidate(workspace, _) => workspace
        case other => fail(s"expected a contract validate command, got $other")
      },
      Right(defaultWorkspace)
    )
  }

  test("--json anywhere in the arguments asks for a JSON usage error") {
    assert(Main.Arguments.isJsonRequested(List("app", "verify", "--bogus", "--json")))
    assert(!Main.Arguments.isJsonRequested(List("app", "verify", "--bogus")))
  }

  test("a workspace path the platform cannot represent is a Left, not a throw") {
    assertEquals(
      parse("i18n", "translate", "--contract-only", "--workspace", "bad\u0000path").left.toOption,
      Some("--workspace is not a valid path: bad\u0000path")
    )
  }
