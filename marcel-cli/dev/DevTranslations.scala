package marcel.cli.dev

import marcel.cli.i18n.{AppCatalogs, I18nFailure}
import marcel.cli.report.Severity
import marcel.cli.workspace.WorkspaceLayout
import marcel.i18n.AppCopy

import java.nio.file.Path

/** What `marcel build` would refuse in the running app's translations.
  *
  * @param readCopy
  *   asks a compiled app for its texts, which takes a process
  */
final class DevTranslations(
    workspace: WorkspaceLayout,
    directory: DevDirectory,
    readCopy: List[Path] => Either[I18nFailure, AppCopy]
):
  private var known = Option.empty[BuiltPart[AppCopy]]

  /** One line per finding. Leaves the app's texts where `marcel i18n` reads them. */
  def findings(server: BuiltPart[List[Path]]): List[String] =
    copyOf(server).fold(
      failure => List(failure.render),
      copy =>
        AppCatalogs
          .check(workspace, copy)
          .filter(_.severity == Severity.Error)
          .map(finding => s"${finding.path}: ${finding.message}")
    )

  private def copyOf(server: BuiltPart[List[Path]]): Either[I18nFailure, AppCopy] =
    known.filter(_.sources == server.sources) match
      case Some(copy) => Right(copy.output)
      case None =>
        known = None
        directory.deleteAppCopy()
        readCopy(server.output).map { copy =>
          directory.writeAppCopy(copy)
          known = Some(BuiltPart(server.sources, copy))
          copy
        }
