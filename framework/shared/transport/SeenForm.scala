package marcel.transport

import marcel.codec.MarcelCodec
import marcel.core.{ClientReqId, EventId}

/** What the form that sent a command showed. */
private[marcel] final case class SeenForm(
    arguments: Map[String, SeenArgument],
    ownCommands: List[ClientReqId]
) derives MarcelCodec:
  def recentOwnCommands: List[ClientReqId] =
    ownCommands.distinct.takeRight(SeenForm.MaxOwnCommands)

private[marcel] object SeenForm:
  val MaxOwnCommands = 100

  /** No form sent the command, or its tab is older than this record. */
  val none: SeenForm = SeenForm(Map.empty, Nil)

/** One argument's field, last filled from the rows committed up to `at`. */
private[marcel] final case class SeenArgument(
    at: EventId,
    // The page put a stored value in the field and it still holds that value.
    wasLeftAlone: Boolean
) derives MarcelCodec
