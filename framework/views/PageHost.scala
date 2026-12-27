package marcel.platform

import marcel.views.ClassMerge

private[marcel] object PageHost:
  def hasDocument: Boolean = false

  def hasElementRegistry: Boolean = false

  def mergeClasses(classes: String): String = ClassMerge.framework(classes)

/** The server renders pages at once, each on its own thread. */
private[marcel] final class PageLocal[A](initial: A):
  private val held: ThreadLocal[A] = ThreadLocal.withInitial(() => initial)

  def value: A = held.get()

  def value_=(next: A): Unit = held.set(next)
