package marcel.forms

import marcel.core.EventId
import marcel.transport.SeenArgument

private[marcel] final case class SeenField(
    // None until the shell names the position of the rows the page read.
    at: Option[EventId],
    // The edits that showed a stored value, None when the page never put one.
    filledWith: Option[Map[String, String]],
    // First edited in this update, so the position the shell names replaces `at`.
    isNewlyEdited: Boolean = false
):
  def isPlaced: Boolean = at.isDefined && !isNewlyEdited
  def placedAt(position: EventId): SeenField = copy(at = Some(position), isNewlyEdited = false)

/** What each field showed, since `opened` if nobody filled or edited it. */
private[marcel] final case class SeenFields(
    opened: Option[EventId],
    byField: Map[String, SeenField]
):
  def filled(field: String, edits: Map[String, String]): SeenFields =
    copy(byField = byField.updated(field, SeenField(None, Some(edits))))

  /** The person edits `field`, which keeps what it showed before. */
  def edited(field: String): SeenFields =
    if byField.contains(field) then this
    else copy(byField = byField.updated(field, of(field).copy(isNewlyEdited = true)))

  def shownAt(position: EventId): SeenFields =
    if opened.isDefined && byField.values.forall(_.isPlaced) then this
    else
      SeenFields(
        opened.orElse(Some(position)),
        byField.view
          .mapValues(field => if field.isPlaced then field else field.placedAt(position))
          .toMap
      )

  def restingAt(position: EventId, fields: Iterable[String]): SeenFields =
    copy(byField = byField ++ fields.map(name => name -> of(name).placedAt(position)))

  /** The person picked what `field` holds, even the value it showed. */
  def chosen(field: String): SeenFields =
    val picked = edited(field)
    picked.copy(byField = picked.byField.updated(field, picked.of(field).copy(filledWith = None)))

  def wasFilledSince(earlier: SeenFields, field: String): Boolean =
    of(field).filledWith.isDefined && of(field) != earlier.of(field)

  /** Shows what was `sent`, except in a field the page filled since `atSend`. */
  def saved(sent: Map[String, Map[String, String]], atSend: SeenFields): SeenFields =
    copy(byField = byField ++ sent.collect {
      case (name, edits) if of(name).filledWith == atSend.of(name).filledWith =>
        name -> of(name).copy(filledWith = Some(edits))
    })

  def argument(field: String, isHeldNow: Map[String, String] => Boolean): Option[SeenArgument] =
    val seen = of(field)
    seen.at.map(SeenArgument(_, wasLeftAlone = seen.filledWith.exists(isHeldNow)))

  private def of(field: String): SeenField = byField.getOrElse(field, SeenField(opened, None))

private[marcel] object SeenFields:
  val unopened: SeenFields = SeenFields(None, Map.empty)
