package marcel.page

import marcel.core.CommandName
import marcel.platform.PageLocal

// Compared by identity: two refusals of one command are two refusals.
private[marcel] final class FieldRefusal private (
    val command: CommandName,
    val fields: Set[String],
    val isOutdatedPage: Boolean,
    // These need no notice: their message moves to where it shows.
    val chosenFields: Set[String]
)

private[marcel] object FieldRefusal:
  def of(
      command: CommandName,
      fields: Set[String],
      isOutdatedPage: Boolean,
      chosenFields: Set[String]
  ): Option[FieldRefusal] =
    Option.when(fields.nonEmpty)(FieldRefusal(command, fields, isOutdatedPage, chosenFields))

private[marcel] object FieldRefusals:

  final case class UnshownFields(
      refusal: FieldRefusal,
      fields: Set[String],
      isFirstDrawing: Boolean
  ):
    def isNoneShown: Boolean = fields == refusal.fields
    def hasUnchosen: Boolean = !fields.subsetOf(refusal.chosenFields)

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

  // Reports the first drawing after a refusal, and each that hides others.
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
          val drawn = open.map { refusal =>
            val unshown = refusal.fields -- shownFields.getOrElse(refusal, Set.empty)
            UnshownFields(refusal, unshown, isFirstDrawing = !unshownBefore.contains(refusal))
          }
          pageState.value =
            State(unshownFields = drawn.map(found => found.refusal -> found.fields).toMap)
          val changed =
            drawn.filter(found => found.fields != unshownBefore.getOrElse(found.refusal, Set.empty))
          if changed.nonEmpty then deliver(changed)
        }
        rendered
      finally pageState.value = pageState.value.copy(fieldsShownInDrawing = None)

  def listen(deliver: List[UnshownFields] => Unit): Unit = listener = Some(deliver)

  def unlisten(deliver: List[UnshownFields] => Unit): Unit =
    if listener.contains(deliver) then listener = None
