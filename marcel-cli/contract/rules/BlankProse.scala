package marcel.cli.contract.rules

import marcel.cli.contract.model.*
import marcel.cli.report.*

private[cli] object BlankProse:
  val Rule: String =
    "Write text with a character outside Unicode separators, controls and formats."

  def diagnostic(
      prose: String,
      code: ContractCode,
      path: String,
      subject: String
  ): Option[Diagnostic] =
    Option.when(NonBlankText.isBlank(prose))(
      Diagnostic(code, path, s"$subject cannot be blank", Some(Rule))
    )
