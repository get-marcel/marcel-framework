package marcel.page

import marcel.core.ClientReqId
import marcel.platform.PageLocal

/** The edit conflicts whose message the page draws, which need no toast. */
private[marcel] object ShownConflicts:
  // A view cannot change the model, so what it shows waits here.
  private val shown: PageLocal[Set[ClientReqId]] = PageLocal(Set.empty)

  def show(refused: ClientReqId): Unit = shown.value = shown.value + refused

  def in[T](pageView: => T): (T, Set[ClientReqId]) =
    shown.value = Set.empty
    val rendered = pageView
    (rendered, shown.value)
