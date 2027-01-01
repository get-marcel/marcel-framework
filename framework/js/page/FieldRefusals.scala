package marcel.page

import marcel.core.CommandName
import marcel.platform.PageLocal

/** One refused submission of a form, for errors in `fields`. Each refusal is a distinct object. */
private[marcel] final class FieldRefusal(val command: CommandName, val fields: Set[String])

/** Finds the field errors that the page does not show, which would leave a refusal unexplained. */
private[marcel] object FieldRefusals:

  /** `fields` are the refused ones that the page did not show; `isUnexplained` when it showed none.
    */
  final case class Unshown(command: CommandName, fields: Set[String], isUnexplained: Boolean)

  private final case class State(
      shown: Option[Map[FieldRefusal, Set[String]]] = None,
      examined: Set[FieldRefusal] = Set.empty
  )

  // A view cannot change the model, so what it shows waits here.
  private val pageState: PageLocal[State] = PageLocal(State())
  private var listener: Option[List[Unshown] => Unit] = None

  def show(refusal: FieldRefusal, fields: Set[String]): Unit =
    val state = pageState.value
    state.shown.foreach { shown =>
      val known = shown.getOrElse(refusal, Set.empty)
      pageState.value = state.copy(shown = Some(shown.updated(refusal, known ++ fields)))
    }

  /** Draws the page and tells the listener about each of its `open` refusals once, at the first
    * drawing after the refusal.
    */
  def pass[T](open: List[FieldRefusal])(pageView: => T): T =
    val examined = pageState.value.examined
    val fresh = open.filterNot(examined)
    if fresh.isEmpty then
      pageState.value = State(examined = examined.intersect(open.toSet))
      pageView
    else
      pageState.value = State(Some(Map.empty), examined)
      try
        val rendered = pageView
        val shown = pageState.value.shown.getOrElse(Map.empty)
        listener.foreach { deliver =>
          pageState.value = State(examined = open.toSet)
          val unshown = fresh.flatMap { refusal =>
            val hidden = refusal.fields -- shown.getOrElse(refusal, Set.empty)
            Option.when(hidden.nonEmpty)(
              Unshown(refusal.command, hidden, isUnexplained = hidden == refusal.fields)
            )
          }
          if unshown.nonEmpty then deliver(unshown)
        }
        rendered
      finally pageState.value = pageState.value.copy(shown = None)

  def listen(deliver: List[Unshown] => Unit): Unit = listener = Some(deliver)

  def unlisten(deliver: List[Unshown] => Unit): Unit =
    if listener.contains(deliver) then listener = None
