package marcel.cli

import io.circe.syntax.*
import marcel.cli.apicard.*
import marcel.cli.cloud.*
import marcel.cli.commands.*
import marcel.cli.dev.*
import marcel.cli.env.CliEnv
import marcel.cli.i18n.*
import marcel.cli.inspection.inventory.*
import marcel.cli.report.*
import marcel.cli.workspace.*

import java.net.http.HttpClient
import java.nio.file.{Files, InvalidPathException, Path, Paths}
import java.time.Duration

object Main:

  def main(args: Array[String]): Unit =
    Arguments.parse(args.toList) match
      case Left(message) =>
        if Arguments.isJsonRequested(args.toList) then
          println(ContractReport.toolError(message).asJson.spaces2)
        else
          System.err.println(message)
          System.err.println(Arguments.usage)
        sys.exit(4)
      case Right(command) =>
        val outcome = run(command)
        val text = outcome.render(command.isJson)
        outcome match
          case Outcome.CloudRefusal(_) => System.err.println(text)
          case Outcome.Cloud(result) =>
            println(text)
            result.notices.foreach(System.err.println(_))
          case _ => println(text)
        sys.exit(outcome.exitCode)

  // Cards and snapshots are successful documents; only reports carry verdicts.
  private[cli] enum Outcome:
    case Report(value: ContractReport, subject: ReportSubject)
    case Card(value: ApiCard)
    case Snapshot(value: AppContractSnapshot)
    case Development(status: DevStatus)
    case Refusal(refusal: DevRefusal)
    case Cloud(result: CloudResult)
    case CloudRefusal(failure: CloudFailure)

    def render(isJson: Boolean): String = this match
      case Report(value, subject) =>
        if isJson then value.asJson.spaces2 else value.renderHuman(subject)
      case Card(value) => if isJson then value.asJson.spaces2 else value.renderHuman
      case Snapshot(value) => value.asJson.spaces2
      case Development(status) => status.toString
      case Refusal(refusal) => refusal.toString
      case Cloud(result) => result.output
      case CloudRefusal(failure) => failure.toString

    def exitCode: Int = this match
      case Report(value, _) => value.exitCode
      case Card(_) | Snapshot(_) | Cloud(_) => 0
      case Development(status) => status.exitCode
      case Refusal(refusal) => refusal.exitCode
      case CloudRefusal(failure) => failure.exitCode

  private[cli] def run(command: Command): Outcome = command match
    case Command.ContractValidate(workspace, _) =>
      Outcome.Report(ContractValidateCommand.run(workspace), ReportSubject.Contract)
    case Command.AppScaffold(workspace, _) =>
      Outcome.Report(AppScaffoldCommand.run(workspace), ReportSubject.Scaffold)
    case Command.AppVerify(workspace, _) =>
      Outcome.Report(AppVerifyCommand.run(workspace), ReportSubject.PublishGate)
    case Command.AppDescribe(workspace, _) =>
      AppDescribeCommand
        .run(workspace)
        .fold(Outcome.Report(_, ReportSubject.ApiCard), Outcome.Card(_))
    case Command.AppSnapshot(workspace, _) =>
      AppSnapshotCommand
        .run(workspace)
        .fold(Outcome.Report(_, ReportSubject.Snapshot), Outcome.Snapshot(_))
    case Command.AppBundle(workspace, _) =>
      Outcome.Report(AppBundleCommand.run(workspace), ReportSubject.Bundle)
    case Command.AppDev(workspace, port) =>
      inApp(workspace)(Outcome.Refusal(runDevServer(workspace, port)))
    case Command.AppDevStatus(workspace) =>
      inApp(workspace)(Outcome.Development(DevStatus.await(workspace)))
    case Command.Cloud(command) =>
      runCloud(command).fold(Outcome.CloudRefusal(_), Outcome.Cloud(_))
    case Command.I18n(workspace, _, mode, scope) =>
      Outcome.Report(
        I18nCommand.run(workspace, I18nOptions(mode = mode, scope = scope), translatorTransport),
        ReportSubject.Translations
      )

  private def runCloud(command: CloudCommand): Either[CloudFailure, CloudResult] =
    CloudSettings.fromEnvironment().flatMap { settings =>
      val http = HttpClient.newBuilder().connectTimeout(Duration.ofSeconds(20)).build()
      CloudCommandRunner(settings, CloudClient(_, http), SystemCloudTerminal).run(command)
    }

  private def inApp(workspace: WorkspaceLayout)(outcome: => Outcome): Outcome =
    if workspace.hasProject then outcome
    else Outcome.Refusal(DevRefusal.NotAnApp(workspace.root))

  private def runDevServer(workspace: WorkspaceLayout, port: Int): DevRefusal =
    CliEnv.sdkRoot().fold(DevRefusal.NotPrepared) { sdkRoot =>
      val httpClient = HttpClient.newBuilder().connectTimeout(Duration.ofSeconds(2)).build()
      DevServer(workspace, port, sdkRoot, httpClient).run()
    }

  private def translatorTransport(): HttpTransport =
    JdkHttpTransport(
      HttpClient.newBuilder().connectTimeout(Duration.ofSeconds(20)).build(),
      requestTimeout = Duration.ofMinutes(3)
    )

  private[cli] enum Command:
    def isJson: Boolean = false

    case ContractValidate(workspace: WorkspaceLayout, override val isJson: Boolean)
    case AppScaffold(workspace: WorkspaceLayout, override val isJson: Boolean)
    case AppVerify(workspace: WorkspaceLayout, override val isJson: Boolean)
    case AppDescribe(workspace: WorkspaceLayout, override val isJson: Boolean)
    case AppSnapshot(workspace: WorkspaceLayout, override val isJson: Boolean)
    case AppBundle(workspace: WorkspaceLayout, override val isJson: Boolean)
    case AppDev(workspace: WorkspaceLayout, port: Int)
    case AppDevStatus(workspace: WorkspaceLayout)
    case Cloud(command: CloudCommand)
    case I18n(
        workspace: WorkspaceLayout,
        override val isJson: Boolean,
        mode: I18nMode,
        scope: I18nScope
    )

  private[cli] object Arguments:
    val usage = s"""Usage:
  marcel contract validate [--json] [--workspace PATH]
  marcel app scaffold      [--json] [--workspace PATH]
  marcel app verify        [--json] [--workspace PATH]
  marcel app describe      [--json] [--workspace PATH]
  marcel app snapshot      [--json] [--workspace PATH]
  marcel app bundle        [--json] [--workspace PATH]
  marcel dev               [--port PORT] [--workspace PATH]
  marcel dev status        [--workspace PATH]
  marcel i18n check        (--jar PATH | --contract-only) [--json] [--workspace PATH]
  marcel i18n translate    (--jar PATH | --contract-only) [--json] [--workspace PATH]
${CloudArguments.usage}

marcel contract validate checks the contract and related workspace files; it never
compiles.

marcel app scaffold writes the managed files and pending stubs the contract
asks for. It is not the publish gate: a clean scaffold does not mean the app
passes. marcel app verify is the gate, and it never writes.

marcel app describe prints the app's machine-made API surface: entities and
their fields, commands and queries with their WIRE names and payload shapes,
effect payloads, temporal rules, write constraints, enums, products, the
access AppMain is given and declared error codes.
Every name is read from compiled TASTy, and a wire name is derived by the
framework's own rule (the spec OBJECT's name, never the args type's). It
compiles the jvm platform only, so the Scala.js-exclusive surfaces — the route
table and page Model/Msg/init/update — are out of scope and the card says so.

marcel app snapshot prints the compiled app's contract inventory from both
platforms, always as JSON; --json selects only the format of the report a
failed inspection prints.

marcel app bundle writes web/app.js as small as it gets, plus a Brotli copy of each
script and stylesheet in web/. marcel build runs it; run it after any other tool
that writes those files.

marcel dev runs the app on this machine, without Docker, until it is stopped. On
every save it rebuilds what changed, restarts the server if it has to and reloads
the open pages. A build that fails leaves the last working version running. The
data stays in data/dev/; delete that folder, with marcel dev stopped, to start over.
It exits with 5 when the app is already running, 6 when the port is in use, 4 for a
wrong option and 1 when it cannot start for another reason.

marcel dev status waits until marcel dev has started and handled every saved file,
then prints the app's address or what failed. It exits with 0 when the app runs the
saved code, 3 when that code fails, 7 when marcel dev is not running, 4 for a wrong
option and 1 when the folder is not an app.

marcel i18n check reports translation coverage and never writes; marcel i18n
translate reconciles the catalogs and fills them through the translator.

marcel login signs this machine in to Marcel Cloud: it opens the browser, where the
person confirms a code. marcel token create makes a token for one app, or for every
app of the account, to set as MARCEL_TOKEN where no browser opens. MARCEL_TOKEN wins
over the sign-in, and MARCEL_CLOUD_URL says where Marcel Cloud is. These commands exit
with 8 when they need a new sign-in or token."""

    private final case class Options(
        workspace: WorkspaceLayout = WorkspaceLayout(Paths.get(".")),
        isJson: Boolean = false,
        port: Int = DevServer.DefaultPort,
        i18nScope: Option[I18nScope] = None
    )

    private enum Selected:
      case ContractValidate, AppScaffold, AppVerify, AppDescribe, AppSnapshot, AppBundle,
        AppDev, AppDevStatus
      case I18n(mode: I18nMode)

      def isI18n: Boolean = this match
        case I18n(_) => true
        case ContractValidate | AppScaffold | AppVerify | AppDescribe | AppSnapshot | AppBundle |
            AppDev | AppDevStatus =>
          false

      def printsJson: Boolean = this match
        case AppDev | AppDevStatus => false
        case ContractValidate | AppScaffold | AppVerify | AppDescribe | AppSnapshot | AppBundle |
            I18n(_) =>
          true

    def isJsonRequested(args: List[String]): Boolean = args.contains("--json")

    private def pathOf(value: String, flag: String = "--workspace"): Either[String, Path] =
      try Right(Paths.get(value).toAbsolutePath.normalize())
      catch case _: InvalidPathException => Left(s"$flag is not a valid path: $value")

    private val scopeConflict =
      "marcel i18n takes --jar PATH or --contract-only, not both: a contract-only run has no app " +
        "artifact to read."

    def parse(args: List[String]): Either[String, Command] =
      CloudArguments.parse(args) match
        case Some(command) => command.map(Command.Cloud(_))
        case None => parseWorkspaceCommand(args)

    private def parseWorkspaceCommand(args: List[String]): Either[String, Command] =
      val selected = args match
        case "contract" :: "validate" :: rest => Some(Selected.ContractValidate -> rest)
        case "app" :: "scaffold" :: rest => Some(Selected.AppScaffold -> rest)
        case "app" :: "verify" :: rest => Some(Selected.AppVerify -> rest)
        case "app" :: "describe" :: rest => Some(Selected.AppDescribe -> rest)
        case "app" :: "snapshot" :: rest => Some(Selected.AppSnapshot -> rest)
        case "app" :: "bundle" :: rest => Some(Selected.AppBundle -> rest)
        case "app" :: "dev" :: "status" :: rest => Some(Selected.AppDevStatus -> rest)
        case "app" :: "dev" :: rest => Some(Selected.AppDev -> rest)
        case "i18n" :: "check" :: rest => Some(Selected.I18n(I18nMode.Check) -> rest)
        case "i18n" :: "translate" :: rest => Some(Selected.I18n(I18nMode.Translate) -> rest)
        case _ => None
      selected.toRight("Unknown command.").flatMap { case (command, rest) =>
        read(command, rest, Options()).flatMap(build(command, _))
      }

    // complexity-allow: preserve flag-specific errors and command rules.
    private def read(
        command: Selected,
        remaining: List[String],
        parsed: Options
    ): Either[String, Options] =
      remaining match
        case Nil => Right(parsed)
        case "--json" :: tail if command.printsJson =>
          read(command, tail, parsed.copy(isJson = true))
        case "--port" :: value :: tail if command == Selected.AppDev =>
          value.toIntOption
            .filter(port => port > 0 && port <= 65535)
            .toRight(s"--port needs a number from 1 to 65535, not '$value'.")
            .flatMap(port => read(command, tail, parsed.copy(port = port)))
        case "--port" :: _ if command == Selected.AppDev => Left("--port needs a number.")
        case "--jar" :: value :: tail if command.isI18n && !value.startsWith("--") =>
          if parsed.i18nScope.isDefined then Left(scopeConflict)
          else
            pathOf(value, "--jar").flatMap(path =>
              read(command, tail, parsed.copy(i18nScope = Some(I18nScope.Full(path))))
            )
        case "--jar" :: _ if command.isI18n => Left("--jar needs a path.")
        case "--contract-only" :: tail if command.isI18n =>
          if parsed.i18nScope.isDefined then Left(scopeConflict)
          else read(command, tail, parsed.copy(i18nScope = Some(I18nScope.ContractOnly)))
        case "--workspace" :: value :: tail if !value.startsWith("--") =>
          pathOf(value).flatMap(path =>
            read(command, tail, parsed.copy(workspace = WorkspaceLayout(path)))
          )
        case "--workspace" :: _ => Left("--workspace needs a path.")
        case flag :: _ => Left(s"Unknown option: $flag")

    private def build(command: Selected, parsed: Options): Either[String, Command] =
      command match
        case Selected.ContractValidate =>
          Right(Command.ContractValidate(parsed.workspace, parsed.isJson))
        case Selected.AppScaffold => Right(Command.AppScaffold(parsed.workspace, parsed.isJson))
        case Selected.AppVerify => Right(Command.AppVerify(parsed.workspace, parsed.isJson))
        case Selected.AppDescribe => Right(Command.AppDescribe(parsed.workspace, parsed.isJson))
        case Selected.AppSnapshot => Right(Command.AppSnapshot(parsed.workspace, parsed.isJson))
        case Selected.AppBundle => Right(Command.AppBundle(parsed.workspace, parsed.isJson))
        case Selected.AppDev => Right(Command.AppDev(parsed.workspace, parsed.port))
        case Selected.AppDevStatus => Right(Command.AppDevStatus(parsed.workspace))
        case Selected.I18n(mode) =>
          for
            scope <- parsed.i18nScope.toRight("marcel i18n requires --jar PATH or --contract-only.")
            _ <- scope match
              case I18nScope.Full(appJar) if !Files.isRegularFile(appJar) =>
                Left(s"--jar must point at a packaged app jar: $appJar")
              case _ => Right(())
          yield Command.I18n(parsed.workspace, parsed.isJson, mode, scope)
