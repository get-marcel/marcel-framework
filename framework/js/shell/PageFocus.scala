package marcel.shell

import cats.effect.IO
import cats.syntax.all.*
import marcel.runtime.BrowserListener
import marcel.ui.Button
import org.scalajs.dom

import scala.annotation.tailrec
import scala.scalajs.js

private[shell] final class PageFocus:
  import PageFocus.*

  // DOM callbacks and the shell's `update` share this state on one thread.
  private var last: Option[LastFocus] = None
  private var openings: List[Opening] = Nil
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
      afterNextRender {
        if submission.contains(sent) then
          submission = Some(sent.copy(progress = Progress.Drawn))
          settleSubmission()
      }
    }

  /** The next render draws another page, which starts with no focus. */
  def pageEntered(): Unit =
    if last.nonEmpty then
      pagesBeingDrawn += 1
      afterNextRender(pagesBeingDrawn -= 1)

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

  private def awaitEnabled(element: dom.Element): Unit =
    if submission.isEmpty then leave()
    else last = Some(LastFocus(element, Standing.Disabled))

  private def leave(): Unit =
    last = last.map(_.copy(standing = Standing.Left))
    submission = None

  private def rendered(records: List[dom.MutationRecord]): Unit =
    followOpeners(records)
    settleSubmission()
    recoverFocus(records)
    recordOpeners(records)

  private def followOpeners(records: List[dom.MutationRecord]): Unit =
    openings = openings.map(opening =>
      if opening.opener.isConnected then opening
      else
        successorsOf(opening.opener, records, openings.filterNot(_ eq opening))
          .find(_.isConnected)
          .fold(opening)(opener => opening.copy(opener = opener))
    )

  private def recoverFocus(records: List[dom.MutationRecord]): Unit =
    last.foreach { current =>
      if pagesBeingDrawn > 0 && !current.element.isConnected then last = None
      else
        current.standing match
          case Standing.Focused | Standing.Disabled if !current.element.isConnected =>
            replace(current.element, records)
          case Standing.Disabled if !isDisabled(current.element) => focus(current.element)
          case Standing.Disabled if submission.isEmpty => leave()
          case _ => ()
    }

  private def recordOpeners(records: List[dom.MutationRecord]): Unit =
    val known = openings.filter(_.surface.isConnected)
    val opener = if pagesBeingDrawn > 0 then None else last.flatMap(_.nearestInPage)
    openings = known ++ opener.toList.flatMap(opener =>
      surfacesAdded(records)
        .filterNot(surface => surface.contains(opener) || known.exists(_.surface eq surface))
        .map(Opening(_, opener))
    )

  private def replace(gone: dom.Element, records: List[dom.MutationRecord]): Unit =
    val redrawn =
      Option.when(gone.id.nonEmpty)(dom.document.getElementById(gone.id)).filter(_ != null)
    if redrawn.exists(isDisabled) then redrawn.foreach(awaitEnabled)
    else if !redrawn.exists(tryFocus(_, shouldScroll = false)) then
      val successors = successorsOf(gone, records, openings)
      val removed = LastFocus(gone, Standing.Removed(successors))
      last = Some(removed)
      // The page's own focus request comes first.
      afterNextRender {
        if last.contains(removed) && active.isEmpty then
          successors.find(tryFocus(_, shouldScroll = false)): Unit
      }

  private def settleSubmission(): Unit =
    submission.foreach { current =>
      if !current.form.isConnected then submission = None
      else if current.form.querySelector(Button.busySelector) != null then
        submission = Some(current.copy(progress = Progress.Busy))
      else if current.progress != Progress.Sent then
        val fields = current.form.querySelectorAll(invalidSelector).toList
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
      if element.matches(focusableSelector) || !element.matches(invalidSelector) then element
      else Option(element.querySelector(focusableSelector)).getOrElse(element)
    val needsTabindex = !target.matches(focusableSelector) && !target.hasAttribute("tabindex")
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
  private val invalidSelector = "[aria-invalid='true']"
  private val focusableSelector =
    "a[href], button, input, select, textarea, summary, [tabindex]:not([tabindex='-1'])"
  private val rowSelector = "li, tr, [role='row'], [role='listitem']"
  private val surfaceSelector =
    "form, dialog, [role='dialog'], [role='alertdialog'], [role='menu'], [data-slot='popover']"
  private val headingSelector = "h1, h2, h3, h4, h5, h6, [role='heading']"
  private val headingScopeSelector = "dialog, [role='dialog'], [role='alertdialog'], main"
  private val watchedAttributes = js.Array("disabled", "aria-invalid", "aria-busy")

  private enum Standing:
    case Focused
    case Left
    case Disabled
    case Removed(successors: List[dom.Element])

  private final case class LastFocus(element: dom.Element, standing: Standing):
    def nearestInPage: Option[dom.Element] =
      val successors = standing match
        case Standing.Removed(successors) => successors
        case _ => Nil
      (element :: successors).find(_.isConnected)

  private final case class Opening(surface: dom.Element, opener: dom.Element)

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
      openings: List[Opening]
  ): List[dom.Element] =
    gapOf(gone, records).toList.flatMap { gap =>
      val replacements = replacementsOf(gap, records)
      List(
        rowsNear(gap),
        replacements.flatMap(elementsIn(_, headingSelector)),
        openersOf(gone, records, openings),
        replacements,
        rowAround(gap).toList,
        controlsBeside(gap),
        headingsAbove(gap)
      ).flatten
    }

  private def gapOf(gone: dom.Element, records: List[dom.MutationRecord]): Option[Gap] =
    records.tails.toList.reverseIterator
      .collect { case record :: later => (record, later) }
      .flatMap((record, later) =>
        record.removedNodes.toList
          .collectFirst { case removed: dom.Element if removed.contains(gone) => removed }
          .zip(elementOf(record.target))
          .map((removed, parent) =>
            Gap(
              removed,
              parent,
              remaining(record.previousSibling, parent, later, _.previousSibling),
              remaining(record.nextSibling, parent, later, _.nextSibling)
            )
          )
      )
      .find(_.parent.isConnected)

  // A sibling may leave after `gone` in the same batch of records.
  @tailrec
  private def remaining(
      sibling: dom.Node | Null,
      parent: dom.Element,
      later: List[dom.MutationRecord],
      siblingIn: dom.MutationRecord => dom.Node
  ): Option[dom.Node] =
    sibling match
      case null => None
      case node: dom.Node if node.parentNode eq parent => Some(node)
      case node: dom.Node =>
        later.dropWhile(!_.removedNodes.toList.exists(_ eq node)) match
          case record :: rest => remaining(siblingIn(record), parent, rest, siblingIn)
          case Nil => None

  private def rowsNear(gap: Gap): List[dom.Element] =
    if gap.removed.matches(rowSelector) then after(gap, rowSelector) ++ before(gap, rowSelector)
    else Nil

  private def rowAround(gap: Gap): Option[dom.Element] =
    Option(gap.parent.closest(s"$rowSelector, $headingScopeSelector"))
      .filter(_.matches(rowSelector))

  private def controlsBeside(gap: Gap): List[dom.Element] =
    before(gap, focusableSelector) ++ after(gap, focusableSelector)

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

  private def elementsIn(root: dom.Element, selector: String): List[dom.Element] =
    List(root).filter(_.matches(selector)) ++ root.querySelectorAll(selector)

  private def surfacesAdded(records: List[dom.MutationRecord]): List[dom.Element] =
    records
      .flatMap(_.addedNodes.toList)
      .collect { case element: dom.Element if element.isConnected => element }
      .flatMap(elementsIn(_, surfaceSelector))
      .distinct

  private def openersOf(
      gone: dom.Element,
      records: List[dom.MutationRecord],
      openings: List[Opening]
  ): List[dom.Element] =
    surfacesOf(gone)
      .flatMap(surface => openings.find(_.surface eq surface))
      .flatMap(opening =>
        if opening.opener.isConnected then List(opening.opener)
        else successorsOf(opening.opener, records, openings.filterNot(_ eq opening))
      )

  private def headingsAbove(gap: Gap): List[dom.Element] =
    val scope = Option(gap.parent.closest(headingScopeSelector)).getOrElse(dom.document.body)
    scope.querySelectorAll(headingSelector).toList.filter(isAbove(_, gap)).reverse

  private def isAbove(title: dom.Element, gap: Gap): Boolean =
    val (end, relation) = gap.next match
      case Some(next) => (next, dom.Node.DOCUMENT_POSITION_PRECEDING)
      case None =>
        (
          gap.parent,
          dom.Node.DOCUMENT_POSITION_PRECEDING | dom.Node.DOCUMENT_POSITION_CONTAINED_BY
        )
    (end.compareDocumentPosition(title) & relation) != 0

  private def surfacesOf(element: dom.Element): List[dom.Element] =
    nodesFrom(element, _.parentNode).collect {
      case ancestor: dom.Element if ancestor.matches(surfaceSelector) => ancestor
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

  // The next render may request its frame only after this call.
  private def afterNextRender(action: => Unit): Unit =
    dom.window.requestAnimationFrame(_ => dom.window.requestAnimationFrame(_ => action): Unit): Unit
