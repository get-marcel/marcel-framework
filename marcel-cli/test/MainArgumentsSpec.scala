package marcel.cli

import marcel.cli.commands.I18nScope
import marcel.cli.i18n.I18nMode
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
    assertEquals(parse("i18n").left.toOption, Some("Unknown command: marcel i18n"))
    assertEquals(
      parse("i18n", "--check", "--contract-only").left.toOption,
      Some("Unknown command: marcel i18n --check")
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
      parse("i18n", "sync", "--contract-only").map {
        case Command.I18n(_, _, mode, _) => mode
        case other => fail(s"expected an i18n command, got $other")
      },
      Right(I18nMode.Sync)
    )
    assertEquals(
      parse("i18n", "check", "--sync", "--contract-only").left.toOption,
      Some("Unknown option: --sync")
    )
  }

  test("marcel i18n takes one scope at most, and the running app without one") {
    assertEquals(
      parse("i18n", "check").map {
        case Command.I18n(_, _, _, scope) => scope
        case other => fail(s"expected an i18n command, got $other")
      },
      Right(I18nScope.RunningApp)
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
      Right(I18nScope.PackagedApp(existingJar))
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
      parse("i18n", "sync", "--contract-only", "--workspace").left.toOption,
      Some("--workspace needs a path.")
    )
    assertEquals(
      parse("i18n", "sync", "--contract-only", "--workspace", "/tmp/app").map {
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
    assertEquals(
      parse("app", "bundle", "--json", "--workspace", "/tmp/app"),
      Right(Command.AppBundle(workspace, isJson = true))
    )
    assertEquals(parse("app", "verify", "--check").left.toOption, Some("Unknown option: --check"))
    assertEquals(
      parse("app", "describe", "--jar", jar).left.toOption,
      Some("Unknown option: --jar")
    )
    assertEquals(
      parse("contract", "validate", "--contract-only").left.toOption,
      Some("Unknown option: --contract-only")
    )
    assertEquals(parse("app").left.toOption, Some("Unknown command: marcel app"))
    assertEquals(
      parse("nonsense", "--workspace", "/tmp/app").left.toOption,
      Some("Unknown command: marcel nonsense")
    )
  }

  test("a refused command points at its own help") {
    def hint(args: String*) = Main.Arguments.helpHint(args.toList)
    assertEquals(hint("app", "verfy"), "Run 'marcel help app' to see how to use it.")
    assertEquals(hint("app", "dev", "--prot"), "Run 'marcel help dev' to see how to use it.")
    assertEquals(hint("whoami", "--json"), "Run 'marcel help whoami' to see how to use it.")
    assertEquals(hint("nonsense"), "Run 'marcel help' to see the commands.")
    assertEquals(hint(), "Run 'marcel help' to see the commands.")
  }

  test("marcel dev takes a port, and its status takes neither a port nor --json") {
    val workspace = WorkspaceLayout(Paths.get("/tmp/app"))
    assertEquals(parse("app", "dev"), Right(Command.AppDev(defaultWorkspace, 8080)))
    assertEquals(
      parse("app", "dev", "--port", "9000", "--workspace", "/tmp/app"),
      Right(Command.AppDev(workspace, 9000))
    )
    assertEquals(
      parse("app", "dev", "status", "--workspace", "/tmp/app"),
      Right(Command.AppDevStatus(workspace))
    )
    assertEquals(parse("app", "dev", "--port").left.toOption, Some("--port needs a number."))
    List("0", "65536", "web").foreach(port =>
      assertEquals(
        parse("app", "dev", "--port", port).left.toOption,
        Some(s"--port needs a number from 1 to 65535, not '$port'.")
      )
    )
    assertEquals(
      parse("app", "dev", "status", "--port", "9000").left.toOption,
      Some("Unknown option: --port")
    )
    assertEquals(parse("app", "dev", "--json").left.toOption, Some("Unknown option: --json"))
  }

  test("app events reads the development database unless told another") {
    val folder = Paths.get("/tmp/app")
    assertEquals(
      parse("app", "events", "--workspace", "/tmp/app"),
      Right(Command.AppEvents(folder.resolve("data/dev/app.db")))
    )
    assertEquals(
      parse("app", "events", "--db", "/tmp/other.db"),
      Right(Command.AppEvents(Paths.get("/tmp/other.db")))
    )
    assertEquals(parse("app", "events", "--db").left.toOption, Some("--db needs a path."))
    assertEquals(parse("app", "events", "--json").left.toOption, Some("Unknown option: --json"))
  }

  test("app events without a database says so and fails") {
    val database = Files.createTempDirectory("marcel-no-database").resolve("app.db")
    val outcome = Main.run(Command.AppEvents(database))
    assertEquals(outcome.exitCode, 1)
    assertEquals(outcome.render(isJson = false), s"There is no database at $database.")
  }

  test("marcel dev and its status refuse a folder that is not an app") {
    val folder = WorkspaceLayout(Files.createTempDirectory("marcel-not-an-app"))
    List(Command.AppDev(folder, 8080), Command.AppDevStatus(folder)).foreach { command =>
      assertEquals(Main.run(command).exitCode, 1)
      assertEquals(
        Main.run(command).render(isJson = false),
        s"${folder.root} is not a Marcel app: it has no project.scala"
      )
    }
  }

  test("the old command names are gone") {
    List(
      List("validate-contract") -> "validate-contract",
      List("sync-contract") -> "sync-contract",
      List("sync-contract", "--check") -> "sync-contract",
      List("contract", "actual") -> "contract actual",
      List("api-card") -> "api-card"
    ).foreach((args, name) =>
      assertEquals(parse(args*).left.toOption, Some(s"Unknown command: marcel $name"))
    )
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
      parse("i18n", "sync", "--contract-only", "--workspace", "bad\u0000path").left.toOption,
      Some("--workspace is not a valid path: bad\u0000path")
    )
  }
