package marcel.transport

import marcel.codec.MarcelCodec
import marcel.core.{ClientReqId, EventId}
import marcel.forms.FormPath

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

/** One argument's field, which showed the rows committed up to `at`. */
private[marcel] final case class SeenArgument(
    at: EventId,
    // The page put a stored value in the field and it still holds that value.
    wasLeftAlone: Boolean
) derives MarcelCodec

private[marcel] object SeenArgument:
  /** The plain arguments, and the position of each `Patch` field. */
  def split(
      seen: Map[String, SeenArgument]
  ): (Map[String, SeenArgument], Map[String, EventId]) =
    val (patched, plain) = seen.partition((path, _) => FormPath.isPatchField(path))
    (plain, patched.map((path, field) => path -> field.at))
