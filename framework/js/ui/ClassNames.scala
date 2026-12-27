package marcel.ui

import marcel.native.ServerClassMerge

import scala.scalajs.js
import scala.scalajs.js.annotation.JSGlobal

/** Requires the framework UI runtime before evaluating component views. */
private[ui] object ClassNames:
  def apply(classes: String): String =
    ServerClassMerge.merge.fold(TailwindMerge.merge(classes))(_(classes))

@js.native
@JSGlobal("MarcelTailwindMerge")
private object TailwindMerge extends js.Object:
  def merge(classes: String): String = js.native
