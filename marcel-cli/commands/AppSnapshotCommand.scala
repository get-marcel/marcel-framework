package marcel.cli.commands

import marcel.cli.drift.*
import marcel.cli.inspection.*
import marcel.cli.inspection.inventory.*
import marcel.cli.report.*
import marcel.cli.workspace.*

/** `marcel app snapshot`: both platforms' inventory, each root read once. */
object AppSnapshotCommand:

  def run(workspace: WorkspaceLayout): Either[ContractReport, AppContractSnapshot] =
    AppInspection
      .inspect(workspace)
      .left
      .map(_.report(InspectingCommand.Contract))
      .flatMap(_.contract.left.map(AppConformance.diverged))
