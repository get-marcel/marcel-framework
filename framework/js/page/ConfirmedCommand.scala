package marcel.page

import marcel.core.*
import marcel.policy.*

final case class ConfirmedCommand(
    clientReqId: ClientReqId,
    command: CommandName,
    patch: DbPatch
):
  def is(spec: CommandSpec[?, ?, ?, ?]): Boolean = spec.name == command
