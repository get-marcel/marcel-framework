package marcel.page

import marcel.core.CommandName
import marcel.platform.PageLocal

// Compared by identity: two refusals of one command are two refusals.
private[marcel] final class FieldRefusal private (
    val command: CommandName,
    val fields: Set[String],
    val isOutdatedPage: Boolean
)

private[marcel] object FieldRefusal:
  def of(
      command: CommandName,
      fields: Set[String],
      isOutdatedPage: Boolean
  ): Option[FieldRefusal] =
    Option.when(fields.nonEmpty)(FieldRefusal(command, fields, isOutdatedPage))

private[marcel] object FieldRefusals:

  final case class UnshownFields(
      command: CommandName,
      fields: Set[String],
      isUnexplained: Boolean,
      isOutdatedPage: Boolean
  )

  private final case class State(
      fieldsShownInDrawing: Option[Map[FieldRefusal, Set[String]]] = None,
      reportedRefusals: Set[FieldRefusal] = Set.empty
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

  // Each refusal is reported once, at the first drawing after it.
  def pass[T](open: List[FieldRefusal])(pageView: => T): T =
    val reportedBefore = pageState.value.reportedRefusals
    val newRefusals = open.filterNot(reportedBefore)
    if newRefusals.isEmpty then
      pageState.value = State(reportedRefusals = reportedBefore.intersect(open.toSet))
      pageView
    else
      pageState.value = State(Some(Map.empty), reportedBefore)
      try
        val rendered = pageView
        val shownFields = pageState.value.fieldsShownInDrawing.getOrElse(Map.empty)
        listener.foreach { deliver =>
          pageState.value = State(reportedRefusals = open.toSet)
          val unshownFields = newRefusals.flatMap { refusal =>
            val hidden = refusal.fields -- shownFields.getOrElse(refusal, Set.empty)
            Option.when(hidden.nonEmpty)(
              UnshownFields(
                refusal.command,
                hidden,
                isUnexplained = hidden == refusal.fields,
                refusal.isOutdatedPage
              )
            )
          }
          if unshownFields.nonEmpty then deliver(unshownFields)
        }
        rendered
      finally pageState.value = pageState.value.copy(fieldsShownInDrawing = None)

  def listen(deliver: List[UnshownFields] => Unit): Unit = listener = Some(deliver)

  def unlisten(deliver: List[UnshownFields] => Unit): Unit =
    if listener.contains(deliver) then listener = None
