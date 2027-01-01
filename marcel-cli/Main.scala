package marcel.cli

import io.circe.syntax.*
import marcel.cli.apicard.*
import marcel.cli.cloud.*
import marcel.cli.commands.*
import marcel.cli.dev.*
import marcel.cli.env.CliEnv
import marcel.cli.i18n.I18nMode
import marcel.cli.inspection.inventory.*
import marcel.cli.report.*
import marcel.cli.workspace.*
import marcel.server.EventLogPrinter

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
          System.err.println(Arguments.helpHint(args.toList))
        sys.exit(4)
      case Right(command) =>
        val outcome = run(command)
        val text = outcome.render(command.isJson)
        outcome match
          case Outcome.CloudRefusal(_) => System.err.println(text)
          case Outcome.Cloud(result) =>
            println(text)
            result.notices.foreach(System.err.println(_))
          // A log can be long, so its events are printed as they are read.
          case Outcome.EventLog(failure) => failure.foreach(System.err.println(_))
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
    case EventLog(failure: Option[EventLogPrinter.Failure])

    def render(isJson: Boolean): String = this match
      case Report(value, subject) =>
        if isJson then value.asJson.spaces2 else value.renderHuman(subject)
      case Card(value) => if isJson then value.asJson.spaces2 else value.renderHuman
      case Snapshot(value) => value.asJson.spaces2
      case Development(status) => status.toString
      case Refusal(refusal) => refusal.toString
      case Cloud(result) => result.output
      case CloudRefusal(failure) => failure.toString
      case EventLog(failure) => failure.fold("")(_.toString)

    def exitCode: Int = this match
      case Report(value, _) => value.exitCode
      case Card(_) | Snapshot(_) | Cloud(_) => 0
      case Development(status) => status.exitCode
      case Refusal(refusal) => refusal.exitCode
      case CloudRefusal(failure) => failure.exitCode
      case EventLog(failure) => if failure.isEmpty then 0 else 1

  private[cli] def run(command: Command): Outcome = command match
    case Command.ContractValidate(workspace, _) =>
      Outcome.Report(ContractValidateCommand.run(workspace), ReportSubject.Contract)
    case command: AppCommand => runApp(command)
    case Command.Cloud(command) =>
      runCloud(command).fold(Outcome.CloudRefusal(_), Outcome.Cloud(_))
    case Command.I18n(workspace, _, mode, scope) =>
      Outcome.Report(
        I18nCommand.run(workspace, mode, scope),
        ReportSubject.Translations
      )

  private def runApp(command: AppCommand): Outcome = command match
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
    case Command.AppEvents(database) =>
      Outcome.EventLog(EventLogPrinter.printToStandardOutput(database).left.toOption)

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

  /** A command of the `marcel app` group. */
  private[cli] sealed trait AppCommand

  private[cli] enum Command:
    def isJson: Boolean = false

    case ContractValidate(workspace: WorkspaceLayout, override val isJson: Boolean)
    case AppScaffold(workspace: WorkspaceLayout, override val isJson: Boolean)
        extends Command,
        AppCommand
    case AppVerify(workspace: WorkspaceLayout, override val isJson: Boolean)
        extends Command,
        AppCommand
    case AppDescribe(workspace: WorkspaceLayout, override val isJson: Boolean)
        extends Command,
        AppCommand
    case AppSnapshot(workspace: WorkspaceLayout, override val isJson: Boolean)
        extends Command,
        AppCommand
    case AppBundle(workspace: WorkspaceLayout, override val isJson: Boolean)
        extends Command,
        AppCommand
    case AppDev(workspace: WorkspaceLayout, port: Int) extends Command, AppCommand
    case AppDevStatus(workspace: WorkspaceLayout) extends Command, AppCommand
    case AppEvents(database: Path) extends Command, AppCommand
    case Cloud(command: CloudCommand)
    case I18n(
        workspace: WorkspaceLayout,
        override val isJson: Boolean,
        mode: I18nMode,
        scope: I18nScope
    )

  private[cli] object Arguments:
    private val groups = Set("app", "contract", "i18n", "token")
    private[cli] val commandsWithHelp = groups ++ Set("login", "logout", "whoami")

    /** Where to read about the command these arguments tried to run. */
    def helpHint(args: List[String]): String = args match
      case "app" :: "dev" :: _ => "Run 'marcel help dev' to see how to use it."
      case command :: _ if commandsWithHelp(command) =>
        s"Run 'marcel help $command' to see how to use it."
      case _ => "Run 'marcel help' to see the commands."

    private def unknownCommand(args: List[String]): String =
      val name = if args.headOption.exists(groups) then args.take(2) else args.take(1)
      s"Unknown command: ${("marcel" :: name).mkString(" ")}"

    private final case class Options(
        workspace: WorkspaceLayout = WorkspaceLayout(Paths.get(".")),
        isJson: Boolean = false,
        port: Int = DevServer.DefaultPort,
        i18nScope: Option[I18nScope] = None,
        database: Option[Path] = None
    )

    private type CommonOptionsCommand = (WorkspaceLayout, Boolean) => Command

    /** The commands whose only options are `--workspace` and `--json`. */
    private val commonOptionsCommands: Map[(String, String), CommonOptionsCommand] = Map(
      ("contract", "validate") -> Command.ContractValidate.apply,
      ("app", "scaffold") -> Command.AppScaffold.apply,
      ("app", "verify") -> Command.AppVerify.apply,
      ("app", "describe") -> Command.AppDescribe.apply,
      ("app", "snapshot") -> Command.AppSnapshot.apply,
      ("app", "bundle") -> Command.AppBundle.apply
    )

    private enum Selected:
      case CommonOptions(create: CommonOptionsCommand)
      case AppDev, AppDevStatus, AppEvents
      case I18n(mode: I18nMode)

      def isI18n: Boolean = this match
        case I18n(_) => true
        case CommonOptions(_) | AppDev | AppDevStatus | AppEvents => false

      def printsJson: Boolean = this match
        case AppDev | AppDevStatus | AppEvents => false
        case CommonOptions(_) | I18n(_) => true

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
        case "app" :: "dev" :: "status" :: rest => Some(Selected.AppDevStatus -> rest)
        case "app" :: "dev" :: rest => Some(Selected.AppDev -> rest)
        case "app" :: "events" :: rest => Some(Selected.AppEvents -> rest)
        case "i18n" :: "check" :: rest => Some(Selected.I18n(I18nMode.Check) -> rest)
        case "i18n" :: "sync" :: rest => Some(Selected.I18n(I18nMode.Sync) -> rest)
        case group :: verb :: rest =>
          commonOptionsCommands.get((group, verb)).map(Selected.CommonOptions(_) -> rest)
        case _ => None
      selected.toRight(unknownCommand(args)).flatMap { case (command, rest) =>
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
        case "--db" :: value :: tail if command == Selected.AppEvents && !value.startsWith("--") =>
          pathOf(value, "--db").flatMap(path =>
            read(command, tail, parsed.copy(database = Some(path)))
          )
        case "--db" :: _ if command == Selected.AppEvents => Left("--db needs a path.")
        case "--jar" :: value :: tail if command.isI18n && !value.startsWith("--") =>
          if parsed.i18nScope.isDefined then Left(scopeConflict)
          else
            pathOf(value, "--jar").flatMap(path =>
              read(command, tail, parsed.copy(i18nScope = Some(I18nScope.PackagedApp(path))))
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
        case Selected.CommonOptions(create) => Right(create(parsed.workspace, parsed.isJson))
        case Selected.AppDev => Right(Command.AppDev(parsed.workspace, parsed.port))
        case Selected.AppDevStatus => Right(Command.AppDevStatus(parsed.workspace))
        case Selected.AppEvents =>
          Right(
            Command.AppEvents(parsed.database.getOrElse(DevDirectory(parsed.workspace).database))
          )
        case Selected.I18n(mode) =>
          parsed.i18nScope.getOrElse(I18nScope.RunningApp) match
            case I18nScope.PackagedApp(appJar) if !Files.isRegularFile(appJar) =>
              Left(s"--jar must point at a packaged app jar: $appJar")
            case scope => Right(Command.I18n(parsed.workspace, parsed.isJson, mode, scope))
