package marcel.page

import marcel.read.*
import marcel.runtime.*

/** What a page holds for one live query: no result yet, or the latest one. */
enum Live[+R]:
  case Pending
  case Ready(value: R)

  def fold[B](whilePending: => B)(ready: R => B): B = this match
    case Pending => whilePending
    case Ready(value) => ready(value)

extension [A, R](spec: LiveQuerySpec[?, ?, A, ?, R])
  /** The latest result for `args`, kept current while every page `view` call reads it. A view call
    * that skips it stops the updates; the next read starts again from `Pending`. A denied query or
    * a result this client cannot decode reads `Pending`; a failed query keeps its last result, or
    * reads `Pending` when it has none. In each case the shell shows one generic notice, once while
    * the page keeps reading the same arguments.
    *
    * {{{
    * CatalogAvailability.watch(CatalogAvailabilityArgs(model.day)).fold(SliceView.skeleton(3)) {
    *   items => ul(items.map(renderItem))
    * }
    * }}}
    */
  def watch(args: A): Live[R] =
    LiveQueryRuntime
      .read(spec.key(args), spec.resultDecoder)
      .fold[Live[R]](Live.Pending)(Live.Ready(_))
