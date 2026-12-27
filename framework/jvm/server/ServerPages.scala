package marcel.server

import io.circe.Json
import marcel.core.RawDb
import marcel.read.LiveQueryKey
import marcel.i18n.Messages
import marcel.native.ServerClassMerge
import marcel.policy.ViewerRows
import marcel.sync.AuthorizedViewer

/** Prototype: runs the app's own views, compiled for the browser, on the server's JVM. */
private[marcel] final class ServerPages private (app: AnyRef):
  private val render = app.getClass.getMethods
    .find(_.getName.endsWith("serverHtml"))
    .getOrElse(throw IllegalStateException("the app's views have no serverHtml"))

  def writeInto(
      index: String,
      path: String,
      rows: ViewerRows[?],
      messages: Messages,
      answer: LiveQueryKey => Option[Json]
  ): String =
    val started = System.nanoTime()
    val visible: RawDb = rows.ofEntities(_ => true)
    val filtered = System.nanoTime()
    val html = render
      .invoke(app, path, visible, rows.viewer: AuthorizedViewer[?], messages, answer)
      .asInstanceOf[Option[String]]
    val rendered = System.nanoTime()
    println(
      s"[server-html] $path rows_us=${(filtered - started) / 1000} " +
        s"render_us=${(rendered - filtered) / 1000} chars=${html.fold(0)(_.length)}"
    )
    html.fold(index)(page =>
      ServerPages.Root.replaceFirstIn(index, java.util.regex.Matcher.quoteReplacement(page))
    )

private[marcel] object ServerPages:
  private val Root = """<div id="root"[^>]*></div>""".r

  lazy val load: Option[ServerPages] =
    Option.when(sys.env.contains("MARCEL_SERVER_PAGES")) {
      val merge = Class.forName("GraalMerge").getConstructor().newInstance()
      ServerClassMerge.merge = Some(
        merge.asInstanceOf[java.util.function.Function[String, String]].apply(_)
      )
      val module = Class.forName("app.App$").getField("MODULE$")
      ServerPages(module.get(null))
    }
