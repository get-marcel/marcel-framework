package marcel.ui

import marcel.read.{Slice, SliceOne}
import tyrian.*
import tyrian.Html.*

/** Default rendering for `Slice` / `SliceOne` reads of `@unbounded` entities: a pulsing skeleton
  * while `Pending`, your content when hydrated. Saves the per-call `.fold(...)` when a generic
  * skeleton is fine; reach for `.fold` directly when the pending state needs to mirror the real
  * layout (table rows, chat bubbles).
  *
  * ```scala
  * SliceView(db.messages.referencing(_.channelId, m.channel)) { ms =>
  *   div(_class := "flex flex-col gap-2")(ms.map(renderMessage)*)
  * }
  * ```
  */
object SliceView:
  def apply[A, M](slice: Slice[A], skeletonRows: Int = 3)(render: List[A] => Html[M]): Html[M] =
    slice.fold(skeleton[M](skeletonRows))(render)

  def one[A, M](slice: SliceOne[A], absent: => Html[M])(render: A => Html[M]): Html[M] =
    slice.fold(skeleton[M](1))(render, absent)

  def skeleton[M](rows: Int): Html[M] =
    val widths = List("w-full", "w-5/6", "w-2/3")
    div(_class := "flex flex-col gap-2 py-2", attribute("data-slot", "slice-skeleton"))(
      (0 until rows).toList.map(i => Skeleton[M](cls = s"h-4 ${widths(i % widths.size)}"))*
    )
