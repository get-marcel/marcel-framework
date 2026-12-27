package marcel.ui

import marcel.platform.PageHost

private[ui] object ClassNames:
  def apply(classes: String): String = PageHost.mergeClasses(classes)
