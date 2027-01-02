package marcel.page

import marcel.core.ClientReqId
import marcel.platform.PageLocal

private[marcel] object ShownConflicts:
  // A view cannot change the model, so what it shows waits here.
  private val shown: PageLocal[Set[ClientReqId]] = PageLocal(Set.empty)

  def show(clientReqId: ClientReqId): Unit = shown.value = shown.value + clientReqId

  def whileDrawing[T](pageView: => T): (T, Set[ClientReqId]) =
    shown.value = Set.empty
    val rendered = pageView
    (rendered, shown.value)
