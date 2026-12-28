package marcel.server

import java.nio.file.Path
import java.util.jar.JarFile
import scala.jdk.CollectionConverters.*
import scala.util.Using

/** Loads the classes `viewClassFile` finds first, and everything else from the server. */
private[marcel] final class ViewsLoader(
    server: ClassLoader,
    viewClassFile: String => Option[Array[Byte]]
) extends ClassLoader(server):

  override def loadClass(name: String, resolve: Boolean): Class[?] =
    getClassLoadingLock(name).synchronized {
      Option(findLoadedClass(name))
        .orElse(viewClass(name))
        .getOrElse(super.loadClass(name, resolve))
    }

  private def viewClass(name: String): Option[Class[?]] =
    viewClassFile(ViewsLoader.fileOf(name)).map(bytes => defineClass(name, bytes, 0, bytes.length))

private[marcel] object ViewsLoader:
  /** Where [[ViewsPackager]] writes the view classes in the app's jar. */
  val Root = "marcel-views/"

  private val Entry = "marcel.views.AppViews"

  def isPackaged(server: ClassLoader): Boolean =
    server.getResource(fileOf(Entry)) != null

  def load(server: ClassLoader): PublicPageViews =
    entryOf(
      ViewsLoader(
        server,
        file => Option(server.getResourceAsStream(file)).map(Using.resource(_)(_.readAllBytes()))
      )
    )

  /** Loads views from a jar of their own, which [[ViewsPackager.writeViews]] writes. */
  def loadJar(views: Path, server: ClassLoader): PublicPageViews =
    // A class loader over the jar would keep reading it after its replacement.
    val classFiles = Using.resource(JarFile(views.toFile)) { jar =>
      jar.entries.asScala
        .filter(entry => entry.getName.startsWith(Root) && entry.getName.endsWith(".class"))
        .map(entry => entry.getName -> Using.resource(jar.getInputStream(entry))(_.readAllBytes()))
        .toMap
    }
    entryOf(ViewsLoader(server, classFiles.get))

  private def entryOf(loader: ViewsLoader): PublicPageViews =
    loader.loadClass(Entry).getConstructor().newInstance().asInstanceOf[PublicPageViews]

  private def fileOf(className: String): String = Root + className.replace('.', '/') + ".class"
