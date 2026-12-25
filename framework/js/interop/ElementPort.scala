package marcel.interop

import cats.effect.IO
import org.scalajs.dom

import scala.concurrent.duration.*

enum ElementCommand(val elemId: String):
  case Focus(override val elemId: String) extends ElementCommand(elemId)

  /** Focus only while the target belongs to this rendered owner; otherwise answer Missing. */
  case FocusWithin(override val elemId: String, ownerElemId: String) extends ElementCommand(elemId)
  case Blur(override val elemId: String) extends ElementCommand(elemId)
  case ScrollIntoView(override val elemId: String) extends ElementCommand(elemId)
  case SelectText(override val elemId: String) extends ElementCommand(elemId)

enum ElementReply:
  case Done
  case Missing(elemId: String)

/** The DOM actions a Model cannot express, on an element the page rendered. Not for setting a value
  * — use a controlled input.
  *
  * ```scala
  * case Msg.SearchOpened =>
  *   (m.copy(isSearchOpen = true), PageEffect.Run(ElementPort.run(ElementCommand.Focus("search"))))
  * ```
  */
object ElementPort extends RequestPort[ElementCommand, ElementReply]:
  private val FramesToWait = 30
  // A hidden tab never paints, so the frame wait alone would never answer.
  private val WaitBudget = 2.seconds

  protected def handle(command: ElementCommand): IO[ElementReply] =
    val awaited = command match
      case ElementCommand.FocusWithin(_, ownerElemId) => awaitElement(ownerElemId, FramesToWait)
      case _ => awaitElement(command.elemId, FramesToWait)
    awaited.timeoutTo(WaitBudget, IO.none).map {
      case Some(readyElement) =>
        val current = command match
          case ElementCommand.FocusWithin(elemId, ownerElemId) =>
            Option(dom.document.getElementById(ownerElemId)).filter(_.isConnected).flatMap {
              owner =>
                Option(dom.document.getElementById(elemId)).collect {
                  case element: dom.HTMLElement if element.isConnected && owner.contains(element) =>
                    element
                }
            }
          case _ => Some(readyElement)
        current match
          case Some(element) =>
            perform(command, element)
            ElementReply.Done
          case None => ElementReply.Missing(command.elemId)
      case None => ElementReply.Missing(command.elemId)
    }

  private def perform(command: ElementCommand, element: dom.HTMLElement): Unit = command match
    case _: ElementCommand.Focus | _: ElementCommand.FocusWithin => element.focus()
    case _: ElementCommand.Blur => element.blur()
    case _: ElementCommand.ScrollIntoView => element.scrollIntoView()
    case _: ElementCommand.SelectText =>
      element match
        case input: dom.html.Input => input.select()
        case textArea: dom.html.TextArea => textArea.select()
        case other => dom.window.getSelection().selectAllChildren(other)

  // Tyrian paints on the next animation frame, so an element the page has just asked for does not
  // exist yet; waiting on frames rather than elapsed time is what makes the retry count meaningful.
  private def awaitElement(elemId: String, framesLeft: Int): IO[Option[dom.HTMLElement]] =
    IO(Option(dom.document.getElementById(elemId)).collect { case found: dom.HTMLElement => found })
      .flatMap:
        case Some(found) => IO.pure(Some(found))
        case None if framesLeft > 0 => nextAnimationFrame *> awaitElement(elemId, framesLeft - 1)
        case None => IO.none

  private def nextAnimationFrame: IO[Unit] =
    IO.async[Unit] { resume =>
      IO {
        val frame = dom.window.requestAnimationFrame(_ => resume(Right(())))
        Some(IO(dom.window.cancelAnimationFrame(frame)))
      }
    }
