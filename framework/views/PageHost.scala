package marcel.platform

import marcel.views.ClassMerge
import org.jsoup.nodes.Document
import org.jsoup.parser.Parser

private[marcel] object PageHost:
  def hasDocument: Boolean = false

  def hasElementRegistry: Boolean = false

  def isServerPage: Boolean = false

  def hasVisitorEntries: Boolean = false

  def afterTakeover(action: => Unit): Unit = action

  def reportFailure(failure: String): Unit = System.err.println(failure)

  /** `html` as the content of its element, closed so that nothing after it joins it. Without the
    * scripts, which `innerHTML` never runs.
    */
  def enclosedHtml(element: String, html: String): String =
    val document = Document.createShell("")
    val _ = document.outputSettings().prettyPrint(false)
    val holder = document.body.appendElement(element)
    val _ = holder.appendChildren(Parser.htmlParser().parseFragmentInput(html, holder, ""))
    val _ = holder.select("script, noscript, plaintext").remove()
    holder.html()

  def mergeClasses(classes: String): String = ClassMerge.framework(classes)

/** The server renders pages at once, each on its own thread. */
private[marcel] final class PageLocal[A](initial: A):
  private val held: ThreadLocal[A] = ThreadLocal.withInitial(() => initial)

  def value: A = held.get()

  def value_=(next: A): Unit = held.set(next)
