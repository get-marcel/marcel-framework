package marcel.cli.dev

import marcel.cli.i18n.{AppCatalogs, I18nFailure}
import marcel.cli.report.Severity
import marcel.cli.workspace.WorkspaceLayout
import marcel.i18n.AppCopy

import java.nio.file.Path
import java.util.concurrent.atomic.AtomicReference

/** Checks the running app's translations as `marcel build` would. */
final class DevTranslations(
    workspace: WorkspaceLayout,
    directory: DevDirectory,
    readCopy: List[Path] => Either[I18nFailure, AppCopy]
):
  private val lastRead = AtomicReference(Option.empty[BuiltPart[AppCopy]])

  /** Also leaves the app's texts where `marcel i18n` reads them. */
  def problems(server: BuiltPart[List[Path]]): TranslationProblems =
    copyOf(server).fold(
      failure => TranslationProblems.TextsUnreadable(failure.render),
      copy =>
        TranslationProblems.Findings(
          AppCatalogs.check(workspace, copy).filter(_.severity == Severity.Error)
        )
    )

  private def copyOf(server: BuiltPart[List[Path]]): Either[I18nFailure, AppCopy] =
    lastRead.get.filter(_.sources == server.sources) match
      case Some(known) => Right(known.output)
      case None =>
        lastRead.set(None)
        directory.deleteAppCopy()
        readCopy(server.output).map { copy =>
          directory.writeAppCopy(copy)
          lastRead.set(Some(BuiltPart(server.sources, copy)))
          copy
        }
