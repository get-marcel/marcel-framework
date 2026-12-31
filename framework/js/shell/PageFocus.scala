package marcel.shell

import cats.effect.IO
import cats.syntax.all.*
import marcel.runtime.BrowserListener
import marcel.ui.Button
import org.scalajs.dom

import scala.scalajs.js

private[shell] final class PageFocus:
  import PageFocus.*

  // DOM callbacks own this state.
  private var last: Option[LastFocus] = None
  private var entrances: List[Entrance] = Nil
  private var submission: Option[Submission] = None
  private var pagesBeingDrawn: Int = 0

  /** Follows the document's focus until the returned release runs. */
  def install: IO[IO[Unit]] =
    for
      stopListening <- List[(String, dom.Event => Unit)](
        "focusin" -> (event => elementOf(event.target).foreach(focused)),
        "focusout" -> (event => elementOf(event.target).foreach(blurred)),
        "mousedown" -> (_ => pressed()),
        "input" -> (_ => submission = None),
        "submit" -> (event =>
          submission = elementOf(event.target).map(Submission(_, Progress.Sent))
        )
      ).traverse((name, onEvent) =>
        BrowserListener.on(dom.document, name, useCapture = true)(onEvent)
      )
      stopWatching <- watchRenders
    yield stopListening.sequence_ *> stopWatching

  /** The app has handled a message, and the next frame draws the result. */
  def messageHandled(): Unit =
    submission.filter(_.progress == Progress.Sent).foreach { sent =>
      afterFrames(2) {
        if submission.contains(sent) then
          submission = Some(sent.copy(progress = Progress.Drawn))
          settleSubmission()
      }
    }

  /** The next render draws another page, which starts with no focus. */
  def pageEntered(): Unit =
    if last.nonEmpty then
      pagesBeingDrawn += 1
      afterFrames(2)(pagesBeingDrawn -= 1)

  private def watchRenders: IO[IO[Unit]] = IO {
    val observer =
      new dom.MutationObserver((records, _) => rendered(records.toList))
    observer.observe(
      dom.document.body,
      new dom.MutationObserverInit:
        subtree = true
        childList = true
        attributes = true
        attributeFilter = watchedAttributes
    )
    IO(observer.disconnect())
  }

  private def focused(element: dom.Element): Unit =
    if !last.exists(_.element eq element) then submission = None
    val known = entrances.filter(_.surface.isConnected)
    entrances = known ++ last
      .flatMap(_.place)
      .toList
      .flatMap(opener =>
        surfacesOf(element)
          .filterNot(surface => surface.contains(opener) || known.exists(_.surface eq surface))
          .map(Entrance(_, opener))
      )
    last = Some(LastFocus(element, Standing.Focused))

  private def blurred(element: dom.Element): Unit =
    // A render that removes or disables the element ends before the microtask.
    dom.window.queueMicrotask { () =>
      if last.contains(LastFocus(element, Standing.Focused)) && element.isConnected &&
        !isActive(element)
      then if isDisabled(element) then awaitEnabled(element) else leave()
    }

  private def pressed(): Unit =
    if !last.exists(_.standing == Standing.Focused) then leave()

  // Only a submission gives the focus back to what it disabled.
  private def awaitEnabled(element: dom.Element): Unit =
    if submission.isEmpty then leave()
    else last = Some(LastFocus(element, Standing.Disabled))

  private def leave(): Unit =
    last = last.map(_.copy(standing = Standing.Left))
    submission = None

  private def rendered(records: List[dom.MutationRecord]): Unit =
    entrances = entrances.map(entrance =>
      if entrance.opener.isConnected then entrance
      else
        successorsOf(entrance.opener, records, entrances.filterNot(_ eq entrance))
          .find(_.isConnected)
          .fold(entrance)(opener => entrance.copy(opener = opener))
    )
    settleSubmission()
    last.foreach { place =>
      if pagesBeingDrawn > 0 && !place.element.isConnected then last = None
      else
        place.standing match
          case Standing.Focused | Standing.Disabled if !place.element.isConnected =>
            replace(place.element, records)
          case Standing.Disabled if !isDisabled(place.element) => focus(place.element)
          case Standing.Disabled if submission.isEmpty => leave()
          case _ => ()
    }

  private def replace(gone: dom.Element, records: List[dom.MutationRecord]): Unit =
    Option.when(gone.id.nonEmpty)(dom.document.getElementById(gone.id)).filter(_ != null) match
      case Some(redrawn) if isDisabled(redrawn) => awaitEnabled(redrawn)
      case Some(redrawn) => focus(redrawn)
      case None =>
        val successors = successorsOf(gone, records, entrances)
        val place = LastFocus(gone, Standing.Removed(successors))
        last = Some(place)
        // The page's own focus request comes first.
        afterFrames(2) {
          if last.contains(place) && active.isEmpty then
            successors.find(tryFocus(_, shouldScroll = false)): Unit
        }

  private def settleSubmission(): Unit =
    submission.foreach { current =>
      if !current.form.isConnected then submission = None
      else if current.form.querySelector(Button.busySelector) != null then
        submission = Some(current.copy(progress = Progress.Busy))
      else if current.progress != Progress.Sent then
        val fields = current.form.querySelectorAll(invalid).toList
        if fields.nonEmpty || current.progress == Progress.Busy then submission = None
        fields.find(tryFocus(_, shouldScroll = true)): Unit
    }

  // Keeps the submission, since the person has not moved.
  private def focus(element: dom.Element, shouldScroll: Boolean = false): Unit =
    val ongoing = submission
    val _ = element
      .asInstanceOf[js.Dynamic]
      .focus(js.Dynamic.literal(preventScroll = !shouldScroll))
    submission = ongoing

  private def tryFocus(element: dom.Element, shouldScroll: Boolean): Boolean =
    val target =
      if element.matches(focusable) || !element.matches(invalid) then element
      else Option(element.querySelector(focusable)).getOrElse(element)
    val needsTabindex = !target.matches(focusable) && !target.hasAttribute("tabindex")
    if needsTabindex then target.setAttribute("tabindex", "-1")
    focus(target, shouldScroll)
    if needsTabindex then
      if isActive(target) then removeTabindexOnceLeft(target)
      else target.removeAttribute("tabindex")
    isActive(target)

  private def removeTabindexOnceLeft(target: dom.Element): Unit =
    lazy val onBlur: js.Function1[dom.Event, Unit] = _ =>
      // Switching windows also fires a blur, but the element stays active.
      if !isActive(target) then
        target.removeAttribute("tabindex")
        target.removeEventListener("blur", onBlur)
    target.addEventListener("blur", onBlur)

private object PageFocus:
  private val invalid = "[aria-invalid='true']"
  private val focusable =
    "a[href], button, input, select, textarea, summary, [tabindex]:not([tabindex='-1'])"
  private val row = "li, tr, [role='row'], [role='listitem']"
  private val surface =
    "form, dialog, [role='dialog'], [role='alertdialog'], [role='menu'], [data-slot='popover']"
  private val heading = "h1, h2, h3, h4, h5, h6, [role='heading']"
  private val headingScope = "dialog, [role='dialog'], [role='alertdialog'], main"
  private val watchedAttributes = js.Array("disabled", "aria-invalid", "aria-busy")

  private enum Standing:
    case Focused
    case Left
    case Disabled
    case Removed(successors: List[dom.Element])

  private final case class LastFocus(element: dom.Element, standing: Standing):
    def place: Option[dom.Element] =
      val successors = standing match
        case Standing.Removed(successors) => successors
        case _ => Nil
      (element :: successors).find(_.isConnected)

  private final case class Entrance(surface: dom.Element, opener: dom.Element)

  private enum Progress:
    case Sent, Drawn, Busy

  private final case class Submission(form: dom.Element, progress: Progress)

  private final case class Gap(
      removed: dom.Element,
      parent: dom.Element,
      previous: Option[dom.Node],
      next: Option[dom.Node]
  )

  private def successorsOf(
      gone: dom.Element,
      records: List[dom.MutationRecord],
      entrances: List[Entrance]
  ): List[dom.Element] =
    gapOf(gone, records).toList.flatMap { gap =>
      val replacements = replacementsOf(gap, records)
      rowsNear(gap) ++ replacements.flatMap(headingsIn) ++ openersOf(gone, records, entrances) ++
        replacements ++ rowAround(gap) ++ controlsBeside(gap) ++ headingsAbove(gap)
    }

  private def gapOf(gone: dom.Element, records: List[dom.MutationRecord]): Option[Gap] =
    records.reverseIterator
      .flatMap(record =>
        record.removedNodes.toList
          .collectFirst { case removed: dom.Element if removed.contains(gone) => removed }
          .zip(elementOf(record.target))
          .map((removed, parent) =>
            Gap(removed, parent, Option(record.previousSibling), Option(record.nextSibling))
          )
      )
      .find(_.parent.isConnected)

  private def rowsNear(gap: Gap): List[dom.Element] =
    if gap.removed.matches(row) then after(gap, row) ++ before(gap, row) else Nil

  private def rowAround(gap: Gap): Option[dom.Element] =
    Option(gap.parent.closest(s"$row, $headingScope")).filter(_.matches(row))

  private def controlsBeside(gap: Gap): List[dom.Element] =
    before(gap, focusable) ++ after(gap, focusable)

  private def after(gap: Gap, selector: String): List[dom.Element] =
    matching(gap.next.toList.flatMap(nodesFrom(_, _.nextSibling)), selector)

  private def before(gap: Gap, selector: String): List[dom.Element] =
    matching(gap.previous.toList.flatMap(nodesFrom(_, _.previousSibling)), selector)

  private def matching(nodes: List[dom.Node], selector: String): List[dom.Element] =
    nodes.collect { case element: dom.Element if element.matches(selector) => element }

  private def replacementsOf(gap: Gap, records: List[dom.MutationRecord]): List[dom.Element] =
    val added = records.flatMap(_.addedNodes.toList)
    (gap.previous.toList ++ gap.next).collect {
      case near: dom.Element if added.exists(_ eq near) => near
    }

  private def headingsIn(element: dom.Element): List[dom.Element] =
    if element.matches(heading) then List(element) else element.querySelectorAll(heading).toList

  private def openersOf(
      gone: dom.Element,
      records: List[dom.MutationRecord],
      entrances: List[Entrance]
  ): List[dom.Element] =
    surfacesOf(gone)
      .flatMap(surface => entrances.find(_.surface eq surface))
      .flatMap(entrance =>
        if entrance.opener.isConnected then List(entrance.opener)
        else successorsOf(entrance.opener, records, entrances.filterNot(_ eq entrance))
      )

  private def headingsAbove(gap: Gap): List[dom.Element] =
    val scope = Option(gap.parent.closest(headingScope)).getOrElse(dom.document.body)
    scope.querySelectorAll(heading).toList.filter(isAbove(_, gap)).reverse

  private def isAbove(title: dom.Element, gap: Gap): Boolean =
    val (end, relation) = gap.next.filter(_.isConnected) match
      case Some(next) => (next, dom.Node.DOCUMENT_POSITION_PRECEDING)
      case None =>
        (
          gap.parent,
          dom.Node.DOCUMENT_POSITION_PRECEDING | dom.Node.DOCUMENT_POSITION_CONTAINED_BY
        )
    (end.compareDocumentPosition(title) & relation) != 0

  private def surfacesOf(element: dom.Element): List[dom.Element] =
    nodesFrom(element, _.parentNode).collect {
      case ancestor: dom.Element if ancestor.matches(surface) => ancestor
    }

  private def nodesFrom(from: dom.Node, step: dom.Node => dom.Node): List[dom.Node] =
    Iterator.iterate(from)(step).takeWhile(_ != null).toList

  private def elementOf(target: Any): Option[dom.Element] = target match
    case element: dom.Element => Some(element)
    case _ => None

  private def active: Option[dom.Element] =
    Option(dom.document.activeElement).filterNot(_ eq dom.document.body)

  private def isActive(element: dom.Element): Boolean = active.exists(_ eq element)

  private def isDisabled(element: dom.Element): Boolean = element.matches(":disabled")

  private def afterFrames(count: Int)(action: => Unit): Unit =
    if count == 0 then action
    else dom.window.requestAnimationFrame(_ => afterFrames(count - 1)(action)): Unit
