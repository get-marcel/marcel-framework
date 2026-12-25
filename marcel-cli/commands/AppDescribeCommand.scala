package marcel.cli.commands

import marcel.cli.apicard.*
import marcel.cli.inspection.*
import marcel.cli.report.*
import marcel.cli.workspace.*

/** `marcel app describe`: the API card of the compiled jvm platform. */
object AppDescribeCommand:

  // Scala.js-only surfaces are listed as exclusions in the card.
  def run(workspace: WorkspaceLayout): Either[ContractReport, ApiCard] =
    AppInspection
      .inspectJvm(workspace)
      .map(inspected => ApiCard.from(inspected.contract, inspected.cardFacts))
      .left
      .map(_.report(InspectingCommand.ApiCard))
