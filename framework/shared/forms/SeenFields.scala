package marcel.forms

import marcel.core.{ClientReqId, EventId}
import marcel.transport.SeenPosition

/** When the page last put a stored value in each field. Typing does not count, so a save can tell
  * whether the value it replaces is the one the person saw. A field the page never filled rests on
  * `opened`, and one waiting for a position holds `None` until the shell knows it.
  */
private[marcel] final case class SeenFields(
    opened: Option[SeenPosition],
    filled: Map[String, Option[SeenPosition]]
):
  def refilled(field: String): SeenFields = copy(filled = filled.updated(field, None))

  def shownAt(position: SeenPosition): SeenFields =
    if opened.isDefined && filled.values.forall(_.isDefined) then this
    else
      SeenFields(
        opened.orElse(Some(position)),
        filled.view.mapValues(_.orElse(Some(position))).toMap
      )

  def restingAt(position: SeenPosition, fields: Iterable[String]): SeenFields =
    copy(filled = filled ++ fields.map(_ -> Some(position)))

  /** After a save: the person also saw what their command `id` stored. */
  def afterSaving(id: ClientReqId): SeenFields =
    def withSave(position: SeenPosition) = position.copy(own = (position.own :+ id).distinct)
    SeenFields(opened.map(withSave), filled.view.mapValues(_.map(withSave)).toMap)

  def positionOf(field: String): Option[SeenPosition] = filled.getOrElse(field, opened)

private[marcel] object SeenFields:
  val unopened: SeenFields = SeenFields(None, Map.empty)

  def openedAt(position: EventId): SeenFields =
    SeenFields(Some(SeenPosition(position, Nil)), Map.empty)
