package marcel.forms

import marcel.core.EventId
import marcel.transport.SeenArgument

private[marcel] final case class SeenField(
    // None until the shell names the position of the rows the page read.
    at: Option[EventId],
    // The edits that showed a stored value, None when the page never put one.
    filledWith: Option[Map[String, String]]
)

/** What each field showed; one the page never filled rests on `opened`. */
private[marcel] final case class SeenFields(
    opened: Option[EventId],
    byField: Map[String, SeenField]
):
  def filled(field: String, edits: Map[String, String]): SeenFields =
    copy(byField = byField.updated(field, SeenField(None, Some(edits))))

  def shownAt(position: EventId): SeenFields =
    if opened.isDefined && byField.values.forall(_.at.isDefined) then this
    else
      SeenFields(
        opened.orElse(Some(position)),
        byField.view.mapValues(field => field.copy(at = field.at.orElse(Some(position)))).toMap
      )

  def restingAt(position: EventId, fields: Iterable[String]): SeenFields =
    copy(byField = byField ++ fields.map(name => name -> of(name).copy(at = Some(position))))

  /** The person picked what `field` holds, even if the page showed the same value. */
  def chosen(field: String): SeenFields =
    copy(byField = byField.updated(field, of(field).copy(filledWith = None)))

  /** Shows what was `sent`, except in a field the page filled since `atSend`. */
  def saved(sent: Map[String, Map[String, String]], atSend: SeenFields): SeenFields =
    copy(byField = byField ++ sent.collect {
      case (name, edits) if of(name).filledWith == atSend.of(name).filledWith =>
        name -> of(name).copy(filledWith = Some(edits))
    })

  def argument(field: String, edits: Map[String, String]): Option[SeenArgument] =
    val SeenField(at, filledWith) = of(field)
    at.map(SeenArgument(_, wasLeftAlone = filledWith.contains(edits)))

  private def of(field: String): SeenField = byField.getOrElse(field, SeenField(opened, None))

private[marcel] object SeenFields:
  val unopened: SeenFields = SeenFields(None, Map.empty)
