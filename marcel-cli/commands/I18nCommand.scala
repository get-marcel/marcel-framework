package marcel.cli.commands

import marcel.cli.i18n.*
import marcel.cli.report.*
import marcel.cli.workspace.*

/** `marcel i18n check|translate`: the app catalogs and contract translation. */
object I18nCommand:

  def run(
      workspace: WorkspaceLayout,
      options: I18nOptions,
      createTransport: () => HttpTransport
  ): ContractReport =
    lazy val transport = createTransport()
    I18nEngine.run(
      workspace,
      options,
      () => I18nEnv.fromEnvironment().map(AnthropicTranslationProvider(_, transport))
    )
