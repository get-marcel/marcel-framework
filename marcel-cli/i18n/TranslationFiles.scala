package marcel.cli.i18n

import marcel.cli.report.*
import marcel.cli.workspace.WorkspaceLayout

/** What the app's catalogs and the contract's translation share as files people edit. */
private[i18n] object TranslationFiles:

  /** An unreadable file may hold translations, so nothing replaces it. */
  def invalid(path: String, message: String): Diagnostic =
    Diagnostic(
      I18nCode.I18nFileInvalid,
      path,
      message,
      hint = Some("Correct the file by hand. marcel i18n sync never replaces one it cannot read.")
    )

  def writeIfChanged(
      workspace: WorkspaceLayout,
      relativePath: String,
      content: String
  ): Option[FileChange] =
    val existing = workspace.read(relativePath)
    Option.when(!existing.contains(content)) {
      workspace.write(relativePath, content)
      FileChange(
        relativePath,
        if existing.isEmpty then FileChangeKind.I18nCreated else FileChangeKind.I18nUpdated
      )
    }
