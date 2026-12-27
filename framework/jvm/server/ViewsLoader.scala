package marcel.server

import scala.util.Using

/** Loads the views the build put beside the server's classes, each under `ViewsLoader.Root`.
  *
  * An app may name a view and a server class alike, so the views have a loader of their own. What
  * it does not hold comes from the server, so both sides share the app's entities and the
  * framework.
  */
private[marcel] final class ViewsLoader(server: ClassLoader) extends ClassLoader(server):

  override def loadClass(name: String, resolve: Boolean): Class[?] =
    getClassLoadingLock(name).synchronized {
      Option(findLoadedClass(name))
        .orElse(viewClass(name))
        .getOrElse(super.loadClass(name, resolve))
    }

  private def viewClass(name: String): Option[Class[?]] =
    val resource = ViewsLoader.Root + name.replace('.', '/') + ".class"
    Option(server.getResourceAsStream(resource)).map { stream =>
      val bytes = Using.resource(stream)(_.readAllBytes())
      defineClass(name, bytes, 0, bytes.length)
    }

private[marcel] object ViewsLoader:
  /** Where [[ViewsPackager]] writes the view classes in the app's jar. */
  val Root = "marcel-views/"

  private val Entry = "marcel.views.AppViews"

  def isPackaged(server: ClassLoader): Boolean =
    server.getResource(Root + Entry.replace('.', '/') + ".class") != null

  def load(server: ClassLoader): PublicPageViews =
    ViewsLoader(server)
      .loadClass(Entry)
      .getConstructor()
      .newInstance()
      .asInstanceOf[PublicPageViews]
