package marcel.ui

import io.circe.{Codec, Decoder, Encoder}
import marcel.interop.{ImperativeWidget, WidgetCodecs, WidgetData, WidgetTagName}
import marcel.i18n.t
import marcel.ui.Internal.{
  ValidatedControl,
  form,
  isDisplaying,
  isRejected,
  rejection,
  validatedControl,
  willValidate
}
import org.scalajs.dom
import scala.scalajs.js
import tyrian.Html.{_class, attribute, onEvent}
import tyrian.{Html, Tag}

private[ui] final case class NativeFeedbackProps(
    group: Option[String],
    canShow: Boolean,
    editRevision: BigInt
) derives Codec.AsObject

@js.native
private trait RootedNode extends js.Object:
  def getRootNode(): dom.Node & dom.NodeSelector = js.native

private[ui] final class NativeFeedbackWidget extends ImperativeWidget[NativeFeedbackProps, Nothing]:
  private final case class Link(control: ValidatedControl, callerInvalid: Option[String])
  private final case class Shown(
      root: dom.Node,
      links: List[Link],
      onReset: js.Function1[dom.Event, Unit]
  )

  // The element outlives renders, so DOM callbacks own this state.
  private var props = NativeFeedbackProps(group = None, canShow = false, editRevision = 0)
  private var shown: Option[Shown] = None
  private var invalidScope: Option[dom.Node] = None

  private val alert = dom.document.createElement("div").asInstanceOf[dom.HTMLDivElement]
  private val generatedId = s"marcel-native-error-${js.Math.random().toString.drop(2)}"
  private val watchedAttributes =
    js.Array((NativeFeedback.validityAttributes + "aria-describedby" + "aria-invalid").toSeq*)
  shadow.appendChild(dom.document.createElement("slot")): Unit
  alert.className = "mt-1 text-body text-destructive"
  alert.setAttribute("role", "alert")
  alert.setAttribute("aria-live", "assertive")
  alert.setAttribute("data-slot", "native-feedback")

  private val clearOnEdit: js.Function1[dom.Event, Unit] = event =>
    if isShowing && isRelated(event.target) then clear()

  private val onInvalid: js.Function1[dom.Event, Unit] = event =>
    for
      owner <- control
      target <- elementOf(event.target).flatMap(validatedControl)
      if props.canShow && shown.isEmpty && target.willValidate && isRelated(target) &&
        speakerFor(groupOf(owner)).exists(_ eq this)
    do show(owner, target)

  private val observer = new dom.MutationObserver((records, _) => onMutations(records.toList))

  addEventListener("input", clearOnEdit, useCapture = true)

  def mount(initial: NativeFeedbackProps): Unit =
    props = initial
    watchInvalid()

  def propsChanged(next: NativeFeedbackProps): Unit =
    if next.group != props.group || next.editRevision != props.editRevision || !next.canShow then
      clear()
    props = next
    watchInvalid()

  def unmount(): Unit =
    clear()
    stopWatchingInvalid()

  private def stopWatchingInvalid(): Unit =
    invalidScope.foreach(_.removeEventListener("invalid", onInvalid, useCapture = true))
    invalidScope = None

  private def watchInvalid(): Unit =
    if !props.canShow then stopWatchingInvalid()
    else
      // Radios capture at the tree root to see unwrapped and form-attribute peers.
      val scope: dom.Node = if props.group.isDefined then treeOf(this) else this
      if !invalidScope.exists(_ eq scope) then
        stopWatchingInvalid()
        scope.addEventListener("invalid", onInvalid, useCapture = true)
        invalidScope = Some(scope)

  private def isShowing: Boolean = shown.nonEmpty

  private def treeOf(node: dom.Node): dom.Node & dom.NodeSelector =
    node.asInstanceOf[RootedNode].getRootNode()

  private def control: Option[ValidatedControl] =
    Option(querySelector("input, textarea, select")).flatMap(validatedControl)

  private def elementOf(target: dom.EventTarget): Option[dom.Element] =
    target match
      case element: dom.Element => Some(element)
      case _ => None

  private def radioOf(member: ValidatedControl): Option[dom.HTMLInputElement] =
    member match
      case input: dom.HTMLInputElement if input.`type` == "radio" && input.name.nonEmpty =>
        Some(input)
      case _ => None

  private def isRadioInGroup(radio: dom.HTMLInputElement, target: dom.EventTarget): Boolean =
    target match
      case other: dom.HTMLInputElement =>
        other.`type` == "radio" && other.name == radio.name && (other.form eq radio.form) &&
        treeOf(other).eq(treeOf(radio))
      case _ => false

  private def groupOf(member: ValidatedControl): List[ValidatedControl] =
    radioOf(member) match
      case None => List(member)
      case Some(radio) =>
        val candidates: List[dom.Node] = Option(radio.form) match
          case Some(owner) => (0 until owner.elements.length).toList.map(owner.elements(_))
          case None => nodesOf(treeOf(radio).querySelectorAll("input"))
        candidates.collect {
          case other: dom.HTMLInputElement if isRadioInGroup(radio, other) => other
        }

  private def wrapperOf(member: ValidatedControl): Option[NativeFeedbackWidget] =
    Option(member.parentElement).collect { case wrapper: NativeFeedbackWidget => wrapper }

  private def speakerFor(group: List[ValidatedControl]): Option[NativeFeedbackWidget] =
    Internal.speakerOf(
      group.flatMap(wrapperOf).filter(_.props.canShow),
      _.isShowing,
      _.control.exists(_.willValidate)
    )

  private def isRelated(target: dom.EventTarget): Boolean =
    control.exists(current =>
      (current eq target) || radioOf(current).exists(isRadioInGroup(_, target))
    )

  // Radio members can mount outside their form while the alert is shown.
  private def scopeRoot(owner: ValidatedControl): dom.Node =
    owner.form
      .filter(form => radioOf(owner).isEmpty && form.contains(owner))
      .getOrElse(treeOf(owner))

  private def show(owner: ValidatedControl, rejected: ValidatedControl): Unit =
    clear()
    val group = groupOf(owner)
    alert.id = if owner.id.nonEmpty then s"${owner.id}-native-error" else generatedId
    alert.textContent = t(rejected.rejection.atField(alert.id).message)
    place(group)
    val links = group.filter(_.willValidate).map(link)
    val root = scopeRoot(owner)
    // A task waits for reset listeners and the browser's default action.
    lazy val onReset: js.Function1[dom.Event, Unit] = event =>
      if owner.form.exists(_ eq event.target) then
        val _ = dom.window.setTimeout(
          () => if !event.defaultPrevented && shown.exists(_.onReset eq onReset) then clear(),
          0
        )
    shown = Some(Shown(root, links, onReset))
    root.addEventListener("change", clearOnEdit, useCapture = true)
    root.addEventListener("reset", onReset, useCapture = true)
    observer.observe(
      this,
      js.Dynamic.literal(childList = true).asInstanceOf[dom.MutationObserverInit]
    )
    observer.observe(
      root,
      js.Dynamic
        .literal(
          attributes = true,
          childList = radioOf(owner).nonEmpty,
          subtree = true,
          attributeFilter = watchedAttributes
        )
        .asInstanceOf[dom.MutationObserverInit]
    )
    NativeFeedback.observeFieldsetsAbove(observer, root)

  private def place(group: List[ValidatedControl]): Unit =
    val anchor: dom.Element = group match
      case first :: others if others.nonEmpty =>
        Iterator
          .iterate(first.parentElement)(_.parentElement)
          .takeWhile(_ != null)
          .find(ancestor => others.forall(other => ancestor.contains(other)))
          .getOrElse(this)
      case _ => this
    Option(anchor.closest("label")) match
      case Some(label) => label.parentNode.insertBefore(alert, label.nextSibling): Unit
      case None => anchor.appendChild(alert): Unit

  private def clear(): Unit =
    shown.foreach { previous =>
      val latest = withCallerWrites(previous, observer.takeRecords().toList)
      observer.disconnect()
      latest.links.foreach(unlink)
      previous.root.removeEventListener("change", clearOnEdit, useCapture = true)
      previous.root.removeEventListener("reset", previous.onReset, useCapture = true)
      Option(alert.parentNode).foreach(_.removeChild(alert))
    }
    shown = None

  // The observer must tell our ARIA writes from caller mutations.
  private def onMutations(records: List[dom.MutationRecord]): Unit =
    shown.foreach { current =>
      shown = Some(withCallerWrites(current, records))
      if records.exists(isControlReplaced) then clear()
      else if records.exists(canChangeValidity) then reconcileGroup()
      shown.foreach { latest =>
        latest.links.foreach(linked => overlay(linked.control))
        val _ = observer.takeRecords()
      }
    }

  private def withCallerWrites(current: Shown, records: List[dom.MutationRecord]): Shown =
    val written = records.filter(_.attributeName == "aria-invalid").map(_.target)
    current.copy(links = current.links.map { linked =>
      if written.exists(_ eq linked.control) then
        linked.copy(callerInvalid = Option(linked.control.getAttribute("aria-invalid")))
      else linked
    })

  private def isControlReplaced(record: dom.MutationRecord): Boolean =
    record.`type` == "childList" && (record.target eq this) &&
      (nodesOf(record.addedNodes) ++ nodesOf(record.removedNodes)).exists(node => !(node eq alert))

  private def canChangeValidity(record: dom.MutationRecord): Boolean =
    record.`type` == "childList" || NativeFeedback.validityAttributes.contains(record.attributeName)

  private def reconcileGroup(): Unit =
    shown.foreach { current =>
      val group = control.toList.flatMap(groupOf)
      val eligible = group.filter(_.willValidate)
      val rejected = eligible.find(_.isRejected)
      if !speakerFor(group).exists(_ eq this) || rejected.isEmpty then clear()
      else
        rejected.foreach { member =>
          val message = t(member.rejection.atField(alert.id).message)
          if alert.textContent != message then alert.textContent = message
        }
        val (retained, removed) =
          current.links.partition(linked => eligible.exists(_ eq linked.control))
        removed.foreach(unlink)
        val added = eligible.filterNot(member => retained.exists(_.control eq member)).map(link)
        shown = Some(current.copy(links = retained ++ added))
    }

  private def nodesOf[N <: dom.Node](nodes: dom.NodeList[N]): List[N] =
    (0 until nodes.length).toList.map(nodes(_))

  private def link(member: ValidatedControl): Link =
    val callerInvalid = Option(member.getAttribute("aria-invalid"))
    overlay(member)
    Link(member, callerInvalid)

  private def overlay(member: ValidatedControl): Unit =
    setDescription(member, shouldLink = true)
    if member.getAttribute("aria-invalid") != "true" then
      member.setAttribute("aria-invalid", "true")

  private def unlink(linked: Link): Unit =
    setDescription(linked.control, shouldLink = false)
    linked.callerInvalid match
      case None => linked.control.removeAttribute("aria-invalid")
      case Some(value) =>
        if linked.control.getAttribute("aria-invalid") != value then
          linked.control.setAttribute("aria-invalid", value)

  private def setDescription(member: ValidatedControl, shouldLink: Boolean): Unit =
    val previous = Option(member.getAttribute("aria-describedby"))
    Internal.linkedDescription(previous, alert.id, shouldLink) match
      case next if next == previous => ()
      case Some(next) => member.setAttribute("aria-describedby", next)
      case None => member.removeAttribute("aria-describedby")

private[ui] object NativeFeedback:
  private val tag = WidgetTagName.fromCompanionClassName(getClass.getName)
  private val propsCodec = summon[Codec[NativeFeedbackProps]]

  ImperativeWidget.registerCodecs(
    tag,
    WidgetCodecs(getClass.getName, propsCodec, summon[WidgetData[Nothing]].codec)
  )

  val validityAttributes = Set(
    "checked",
    "data-marcel-checked",
    "disabled",
    "form",
    "id",
    "max",
    "maxlength",
    "min",
    "minlength",
    "multiple",
    "name",
    "pattern",
    "readonly",
    "required",
    "step",
    "type"
  )

  // A disabled fieldset bars its controls without changing their attributes.
  def observeFieldsetsAbove(observer: dom.MutationObserver, node: dom.Node): Unit =
    Iterator
      .iterate(node.parentNode)(_.parentNode)
      .takeWhile(_ != null)
      .collect { case fieldset: dom.HTMLFieldSetElement => fieldset }
      .foreach(
        observer.observe(
          _,
          js.Dynamic
            .literal(attributes = true, attributeFilter = js.Array("disabled"))
            .asInstanceOf[dom.MutationObserverInit]
        )
      )

  // Tyrian patches the control, so the element must leave it in place.
  def around[M](control: Html[M], props: NativeFeedbackProps, isPeer: Boolean): Html[M] =
    if hasRegistry then defined
    Tag(
      tag.value,
      List(
        attribute(ImperativeWidget.PropsAttribute, propsCodec(props).noSpaces),
        _class := (if isPeer then "peer contents" else "contents")
      ),
      List(control),
      None
    )

  // customElements.define accepts each tag once.
  private lazy val defined: Unit =
    ImperativeWidget.define(tag, js.constructorOf[NativeFeedbackWidget])

  // Node has no registry, so its markup stays an inert tag.
  def hasRegistry: Boolean =
    ImperativeWidget.isBrowser &&
      js.typeOf(js.Dynamic.global.window) != "undefined" &&
      !js.isUndefined(dom.window.customElements)

private[ui] final class NativeAcceptanceWidget extends ImperativeWidget[String, Unit]:
  // A scheduled DOM callback can outlive the draft that armed it.
  private var pendingDraft: Option[String] = None

  private val observer =
    new dom.MutationObserver((_, _) => if pendingDraft.exists(isAccepted) then deliver())

  def mount(draft: String): Unit = arm(draft)

  def propsChanged(draft: String): Unit = arm(draft)

  def unmount(): Unit =
    pendingDraft = None
    observer.disconnect()

  private def arm(draft: String): Unit =
    observer.disconnect()
    pendingDraft = Some(draft)
    dom.window.queueMicrotask(() =>
      if pendingDraft.contains(draft) then if isAccepted(draft) then deliver() else observe()
    )

  private def deliver(): Unit =
    pendingDraft = None
    observer.disconnect()
    emit(())

  private def observe(): Unit =
    editor.foreach { control =>
      observer.observe(
        control,
        js.Dynamic
          .literal(
            attributes = true,
            attributeFilter = js.Array(NativeFeedback.validityAttributes.toSeq*)
          )
          .asInstanceOf[dom.MutationObserverInit]
      )
      NativeFeedback.observeFieldsetsAbove(observer, control)
    }

  private def editor: Option[ValidatedControl] =
    Option(previousElementSibling).flatMap(validatedControl)

  private def isAccepted(draft: String): Boolean =
    editor.exists(control =>
      control.isDisplaying(draft) && (!control.willValidate || !control.isRejected)
    )

private[ui] object NativeAcceptance:
  private val tag = WidgetTagName.fromCompanionClassName(getClass.getName)
  private val draftCodec = Codec.from(Decoder.decodeString, Encoder.encodeString)
  private val unitCodec = Codec.from(Decoder.decodeUnit, Encoder.encodeUnit)

  ImperativeWidget.registerCodecs(tag, WidgetCodecs(getClass.getName, draftCodec, unitCodec))

  def watch[M](draft: String, onAccepted: => M): Html[M] =
    if NativeFeedback.hasRegistry then defined
    Tag(
      tag.value,
      List(
        attribute(ImperativeWidget.PropsAttribute, draftCodec(draft).noSpaces),
        attribute("hidden", ""),
        onEvent[dom.Event, M](
          ImperativeWidget.EventName,
          _ => onAccepted
        ).noPreventDefault.noStopPropagation
      ),
      Nil,
      None
    )

  private lazy val defined: Unit =
    ImperativeWidget.define(tag, js.constructorOf[NativeAcceptanceWidget])
