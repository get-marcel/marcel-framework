package marcel.shell

import cats.effect.IO
import org.scalajs.dom

import scala.scalajs.js

/** Keeps the keyboard's place on the page when a render takes the focused element away.
  *
  *   - An element that a render disabled gets the focus back once it is enabled again.
  *   - After a refused submission, the focus goes to the form's first field with
  *     `aria-invalid="true"`, unless the person has typed or moved since.
  *   - When the focused element leaves the page, the focus goes to the next row, else the previous
  *     one. If a form or dialog left with it, the focus goes back to where the person was before
  *     entering that. Otherwise it goes to the heading above. A new URL starts with no focus.
  *
  * It also stops a second click on a busy `Button`, which stays focusable.
  */
private[shell] object PageFocus:
  private lazy val installed: Unit = new PageFocus(dom.document).start()

  val install: IO[Unit] = IO(installed)

  private val busyButton = "button[aria-busy='true'][aria-disabled='true']"
  private val invalid = "[aria-invalid='true']"
  private val focusable =
    "a[href], button, input, select, textarea, summary, [tabindex]:not([tabindex='-1'])"
  private val row = "li, tr, [role='row'], [role='listitem']"
  private val surface = "form, dialog, [role='dialog'], [role='alertdialog']"
  private val heading = "h1, h2, h3, h4, h5, h6, [role='heading']"
  private val watchedAttributes = js.Array("disabled", "aria-invalid", "aria-busy")

  private final case class Held(element: dom.HTMLElement, url: String)

  /** Where the person was before the focus first entered a form or dialog. */
  private final case class Entrance(surface: dom.Element, opener: dom.HTMLElement)

  private final case class Submission(form: dom.Element, origin: Option[dom.HTMLElement])

  /** Where a removed subtree was. */
  private final case class Gap(
      removed: dom.Element,
      parent: dom.Element,
      previous: Option[dom.Node],
      next: Option[dom.Node]
  )

private final class PageFocus(document: dom.HTMLDocument):
  import PageFocus.*

  // DOM callbacks own this state.
  private var held: Option[Held] = None
  private var latest: Option[dom.HTMLElement] = None
  private var entrances: List[Entrance] = Nil
  private var submission: Option[Submission] = None
  private var gap: Option[Gap] = None

  def start(): Unit =
    listen("focusin")(event => htmlElement(event.target).foreach(focused))
    listen("mousedown")(event => releaseIfLeft(event.target))
    listen("input")(_ => submission = None)
    listen("submit")(event => htmlElement(event.target).foreach(submitted))
    listen("click")(event =>
      if htmlElement(event.target).exists(_.closest(busyButton) != null) then
        event.preventDefault()
        event.stopImmediatePropagation()
    )
    new dom.MutationObserver((records, _) => onRender(records.toList)).observe(
      document,
      js.Dynamic
        .literal(
          subtree = true,
          childList = true,
          attributes = true,
          attributeFilter = watchedAttributes
        )
        .asInstanceOf[dom.MutationObserverInit]
    )

  private def listen(name: String)(onEvent: dom.Event => Unit): Unit =
    document.addEventListener(name, (event: dom.Event) => onEvent(event), useCapture = true)

  private def focused(element: dom.HTMLElement): Unit =
    held = Some(Held(element, dom.window.location.href))
    gap = None
    val known = entrances.filter(_.surface.isConnected)
    entrances = known ++ latest.toList.flatMap(opener =>
      surfacesOf(element)
        .filterNot(surface => surface.contains(opener) || known.exists(_.surface eq surface))
        .map(Entrance(_, opener))
    )
    latest = Some(element)

  // The browser moves the focus only after the event.
  private def releaseIfLeft(target: dom.EventTarget): Unit =
    held.foreach { pressed =>
      val isInside = htmlElement(target).exists(pressed.element.contains)
      dom.window.setTimeout(
        () => if !isInside && held.contains(pressed) && isUnfocused then held = None,
        0
      ): Unit
    }

  private def submitted(form: dom.HTMLElement): Unit =
    val current = Submission(form, active)
    submission = None
    // The next frame draws the submission; until then the form shows its previous errors.
    afterFrames(2) {
      if submission.isEmpty && isAtOrigin(current) then
        submission = Some(current)
        settleSubmission()
    }

  private def onRender(records: List[dom.MutationRecord]): Unit =
    held.foreach { last =>
      if last.element.isConnected then
        gap = None
        if records.exists(_.attributeName == "disabled") then
          // The browser drops the focus of a disabled element only as it draws.
          afterFrames(2)(resume(last))
      else if gap.isEmpty then
        gap = gapOf(last.element, records)
        // The page's own focus request, or its navigation, comes first.
        afterFrames(2)(fillGap(last))
    }
    settleSubmission()

  private def resume(last: Held): Unit =
    if held.contains(last) && isUnfocused && !isDisabled(last.element) then focus(last.element)

  private def settleSubmission(): Unit =
    submission.foreach { current =>
      if !current.form.isConnected || !isAtOrigin(current) then submission = None
      else if current.form.querySelector("[aria-busy='true']") == null then
        val fields = elements(current.form.querySelectorAll(invalid))
        if fields.nonEmpty then
          submission = None
          fields.find(field => tryFocus(field, shouldScroll = true)): Unit
    }

  private def isAtOrigin(current: Submission): Boolean =
    isUnfocused || current.origin.exists(origin => active.exists(_ eq origin))

  private def fillGap(last: Held): Unit =
    val left = gap
    gap = None
    if held.contains(last) && isUnfocused && dom.window.location.href == last.url then
      held = None
      left.filter(_.parent.isConnected).foreach { place =>
        (rowsNear(place) ++ openersOf(place, last.element) ++ headingAbove(place))
          .find(tryFocus(_, shouldScroll = false)): Unit
      }

  private def gapOf(element: dom.HTMLElement, records: List[dom.MutationRecord]): Option[Gap] =
    records.reverseIterator
      .flatMap(record =>
        nodes(record.removedNodes)
          .collectFirst { case removed: dom.Element if removed.contains(element) => removed }
          .zip(Option(record.target).collect { case parent: dom.Element => parent })
          .map((removed, parent) =>
            Gap(removed, parent, Option(record.previousSibling), Option(record.nextSibling))
          )
      )
      .find(_.parent.isConnected)

  private def rowsNear(place: Gap): List[dom.HTMLElement] =
    if !place.removed.matches(row) then Nil
    else
      (place.next.iterator.flatMap(siblings(_, _.nextSibling)) ++
        place.previous.iterator.flatMap(siblings(_, _.previousSibling))).collectFirst {
        case near: dom.HTMLElement if near.isConnected && near.matches(row) => near
      }.toList

  private def openersOf(place: Gap, element: dom.HTMLElement): List[dom.HTMLElement] =
    surfacesOf(element)
      .filter(place.removed.contains)
      .flatMap(surface => entrances.find(_.surface eq surface))
      .map(_.opener)
      .filter(opener => opener.isConnected && !isDisabled(opener))

  private def surfacesOf(element: dom.Element): List[dom.Element] =
    Iterator
      .iterate[dom.Node](element)(_.parentNode)
      .takeWhile(_ != null)
      .collect { case ancestor: dom.Element if ancestor.matches(surface) => ancestor }
      .toList

  private def headingAbove(place: Gap): List[dom.HTMLElement] =
    val scope = Option(place.parent.closest("dialog, [role='dialog'], [role='alertdialog'], main"))
      .getOrElse(document.body)
    elements(scope.querySelectorAll(heading))
      .filter(isAbove(_, place))
      .reverse

  private def isAbove(title: dom.HTMLElement, place: Gap): Boolean =
    val (end, relation) = place.next.filter(_.isConnected) match
      case Some(next) => (next, dom.Node.DOCUMENT_POSITION_PRECEDING)
      case None =>
        (
          place.parent,
          dom.Node.DOCUMENT_POSITION_PRECEDING | dom.Node.DOCUMENT_POSITION_CONTAINED_BY
        )
    (end.compareDocumentPosition(title) & relation) != 0

  private def tryFocus(element: dom.HTMLElement, shouldScroll: Boolean): Boolean =
    val target =
      if element.matches(focusable) then element
      else
        Option(element.querySelector(focusable))
          .collect { case inner: dom.HTMLElement if element.matches(invalid) => inner }
          .getOrElse(element)
    val needsTabindex = !target.matches(focusable) && !target.hasAttribute("tabindex")
    if needsTabindex then target.setAttribute("tabindex", "-1")
    focus(target, shouldScroll)
    val isFocused = active.exists(_ eq target)
    if needsTabindex then
      if isFocused then
        target.addEventListener(
          "blur",
          (_: dom.Event) => target.removeAttribute("tabindex"),
          new dom.EventListenerOptions:
            once = true
        )
      else target.removeAttribute("tabindex")
    isFocused

  private def focus(element: dom.HTMLElement, shouldScroll: Boolean = false): Unit =
    val _ = element
      .asInstanceOf[js.Dynamic]
      .focus(js.Dynamic.literal(preventScroll = !shouldScroll))

  private def active: Option[dom.HTMLElement] =
    htmlElement(document.activeElement).filterNot(_ eq document.body)

  private def isUnfocused: Boolean = active.isEmpty

  private def isDisabled(element: dom.HTMLElement): Boolean = element.matches(":disabled")

  private def afterFrames(count: Int)(action: => Unit): Unit =
    if count == 0 then action
    else dom.window.requestAnimationFrame(_ => afterFrames(count - 1)(action)): Unit

  private def siblings(from: dom.Node, step: dom.Node => dom.Node): Iterator[dom.Node] =
    Iterator.iterate(from)(step).takeWhile(_ != null)

  private def htmlElement(target: Any): Option[dom.HTMLElement] = target match
    case element: dom.HTMLElement => Some(element)
    case _ => None

  private def nodes(list: dom.NodeList[dom.Node]): List[dom.Node] =
    (0 until list.length).toList.map(list(_))

  private def elements(list: dom.NodeList[dom.Element]): List[dom.HTMLElement] =
    (0 until list.length).toList.map(list(_)).flatMap(htmlElement)
