package marcel.page

import marcel.core.CommandName
import marcel.platform.PageLocal

// Compared by identity: two refusals of one command are two refusals.
private[marcel] final class FieldRefusal private (
    val command: CommandName,
    val fields: Set[String],
    val isOutdatedPage: Boolean,
    // These need no notice: their message moves to where it shows.
    val customizedFields: Set[String]
)

private[marcel] object FieldRefusal:
  def of(
      command: CommandName,
      fields: Set[String],
      isOutdatedPage: Boolean,
      customizedFields: Set[String]
  ): Option[FieldRefusal] =
    Option.when(fields.nonEmpty)(FieldRefusal(command, fields, isOutdatedPage, customizedFields))

private[marcel] object FieldRefusals:

  final case class UnshownFields(
      refusal: FieldRefusal,
      fields: Set[String],
      isFirstDrawing: Boolean
  ):
    def isNoneShown: Boolean = fields == refusal.fields
    def hasUncustomized: Boolean = !fields.subsetOf(refusal.customizedFields)

  private final case class State(
      fieldsShownInDrawing: Option[Map[FieldRefusal, Set[String]]] = None,
      unshownFields: Map[FieldRefusal, Set[String]] = Map.empty
  )

  // A view cannot change the model, so what it shows waits here.
  private val pageState: PageLocal[State] = PageLocal(State())
  private var listener: Option[List[UnshownFields] => Unit] = None

  def show(refusal: FieldRefusal, fields: Set[String]): Unit =
    val state = pageState.value
    state.fieldsShownInDrawing.foreach { shownFields =>
      val known = shownFields.getOrElse(refusal, Set.empty)
      pageState.value =
        state.copy(fieldsShownInDrawing = Some(shownFields.updated(refusal, known ++ fields)))
    }

  // A step or tab can show or hide a field after the first drawing.
  def pass[T](open: List[FieldRefusal])(pageView: => T): T =
    if open.isEmpty then
      pageState.value = State()
      pageView
    else
      val unshownBefore = pageState.value.unshownFields
      pageState.value = State(Some(Map.empty), unshownBefore)
      try
        val rendered = pageView
        val shownFields = pageState.value.fieldsShownInDrawing.getOrElse(Map.empty)
        listener.foreach { deliver =>
          val unshownNow = open.map { refusal =>
            val unshown = refusal.fields -- shownFields.getOrElse(refusal, Set.empty)
            UnshownFields(refusal, unshown, isFirstDrawing = !unshownBefore.contains(refusal))
          }
          pageState.value =
            State(unshownFields = unshownNow.map(found => found.refusal -> found.fields).toMap)
          val changedSinceBefore = unshownNow.filter(found =>
            found.fields != unshownBefore.getOrElse(found.refusal, Set.empty)
          )
          if changedSinceBefore.nonEmpty then deliver(changedSinceBefore)
        }
        rendered
      finally pageState.value = pageState.value.copy(fieldsShownInDrawing = None)

  def listen(deliver: List[UnshownFields] => Unit): Unit = listener = Some(deliver)

  def unlisten(deliver: List[UnshownFields] => Unit): Unit =
    if listener.contains(deliver) then listener = None
