package marcel.cli.commands

import marcel.cli.dev.{DevDirectory, DevStatus}
import marcel.cli.i18n.*
import marcel.cli.report.*
import marcel.cli.workspace.*
import marcel.i18n.AppCopy

import java.nio.file.Path

/** What `marcel i18n` works on. */
enum I18nScope:
  case PackagedApp(jar: Path)

  /** The app that `marcel dev` runs. */
  case RunningApp
  case ContractOnly

/** `marcel i18n check|sync`: the app's catalogs, or the contract's translation. */
object I18nCommand:

  def run(workspace: WorkspaceLayout, mode: I18nMode, scope: I18nScope): ContractReport =
    scope match
      case I18nScope.ContractOnly => I18nEngine.runContract(workspace, mode)
      case I18nScope.PackagedApp(jar) =>
        AppCopyReader
          .readJar(jar)
          .fold(
            failure => ContractReport.from(None, List(unreadable(jar, failure))),
            I18nEngine.runApp(workspace, mode, _)
          )
      case I18nScope.RunningApp =>
        runningCopy(workspace).fold(ContractReport.toolError, I18nEngine.runApp(workspace, mode, _))

  private def runningCopy(workspace: WorkspaceLayout): Either[String, AppCopy] =
    DevStatus.await(workspace) match
      case DevStatus.NotRunning =>
        Left("marcel dev is not running for this app. Start it, or pass --jar PATH.")
      case failed: DevStatus.Failed => Left(failed.toString)
      case _: DevStatus.Ready =>
        DevDirectory(workspace)
          .readAppCopy()
          .toRight("marcel dev could not read the app's texts. marcel dev status says why.")

  private def unreadable(jar: Path, failure: I18nFailure): Diagnostic =
    Diagnostic(
      I18nCode.I18nFileInvalid,
      jar.toString,
      failure.render,
      hint = Some("Package the app first, then pass --jar <candidate.jar>.")
    )
