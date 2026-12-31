package marcel.cli.commands

import marcel.cli.dev.{DevDirectory, DevStatus, TranslationProblems}
import marcel.cli.i18n.*
import marcel.cli.report.*
import marcel.cli.workspace.*
import marcel.i18n.AppCopy

import java.nio.file.Path

enum I18nScope:
  case PackagedApp(jar: Path)

  /** The app that `marcel dev` runs. */
  case RunningApp
  case ContractOnly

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
      case DevStatus.Ready(_, _, _, TranslationProblems.TextsUnreadable(reason)) => Left(reason)
      case DevStatus.Ready(_, _, _, TranslationProblems.Findings(_)) =>
        DevDirectory(workspace).readAppCopy().left.map(_.render)

  private def unreadable(jar: Path, failure: I18nFailure): Diagnostic =
    val hint = failure match
      case _: I18nFailure.UnexpectedShape =>
        "Another version of Marcel packaged this app. Package it again, then pass the new jar."
      case _ => "Package the app first, then pass --jar <candidate.jar>."
    Diagnostic(
      I18nCode.I18nFileInvalid,
      jar.toString,
      failure.render,
      hint = Some(hint)
    )
