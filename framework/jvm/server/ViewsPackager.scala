package marcel.server

import java.io.File
import java.net.URLClassLoader
import java.nio.file.{Files, Path}
import java.util.zip.{ZipEntry, ZipFile, ZipOutputStream}
import scala.jdk.CollectionConverters.*
import scala.util.Using

/** Adds an app's views, compiled for the JVM, to its server jar where [[ViewsLoader]] finds them:
  *
  * {{{
  * java -cp <app.jar> marcel.server.ViewsPackager <app.jar> <view classes dir> <class path> <new jar>
  * }}}
  *
  * The class path is what the views compiled against. Library classes the server jar has too are
  * left out, so a row means the same on both sides.
  */
object ViewsPackager:
  def main(args: Array[String]): Unit = args match
    case Array(serverJar, viewClasses, classpath, target) =>
      val libraries = classpath.split(File.pathSeparator).toList.map(Path.of(_))
      write(Path.of(serverJar), Path.of(viewClasses), libraries, Path.of(target))
    case _ =>
      System.err.println(
        "usage: ViewsPackager <app jar> <view classes dir> <class path> <new jar>"
      )
      sys.exit(2)

  private[marcel] def write(
      serverJar: Path,
      viewClasses: Path,
      libraries: List[Path],
      target: Path
  ): Unit =
    Using.Manager { use =>
      val server = use(ZipFile(serverJar.toFile))
      val serverEntries =
        entriesOf(server).filterNot((name, _) => name.startsWith(ViewsLoader.Root))
      val added = libraries.filter(library =>
        Files.isRegularFile(library) && !Files.isSameFile(library, serverJar)
      )
      val views = viewEntries(viewClasses, added, server.getEntry(_) != null, use)
      save(serverEntries ++ views, target, use)
    }.get

  /** Writes a jar with the views alone, for [[ViewsLoader.loadJar]]. Library classes on the
    * `server` class path are left out.
    */
  def writeViews(
      viewClasses: Path,
      libraries: List[Path],
      server: List[Path],
      target: Path
  ): Unit =
    Using.Manager { use =>
      val serverClasses = use(URLClassLoader(server.map(_.toUri.toURL).toArray, null))
      val added =
        libraries.filter(library => Files.isRegularFile(library) && !server.contains(library))
      save(
        viewEntries(viewClasses, added, serverClasses.findResource(_) != null, use),
        target,
        use
      )
    }.get

  private type Entry = (String, () => Array[Byte])

  private def viewEntries(
      viewClasses: Path,
      libraries: List[Path],
      isInServer: String => Boolean,
      use: Using.Manager
  ): Iterator[Entry] =
    val own = classFilesUnder(viewClasses).iterator.map(file =>
      viewClasses.relativize(file).asScala.mkString("/") -> (() => Files.readAllBytes(file))
    )
    val added = libraries.iterator
      .flatMap(library => entriesOf(use(ZipFile(library.toFile))))
      .filter((name, _) => isClass(name) && !isInServer(name))
    (own ++ added).map((name, read) => (ViewsLoader.Root + name) -> read)

  private def entriesOf(jar: ZipFile): Iterator[Entry] =
    jar.entries.asScala
      .filterNot(_.isDirectory)
      .map(entry => entry.getName -> (() => jar.getInputStream(entry).readAllBytes()))

  private def save(entries: Iterator[Entry], target: Path, use: Using.Manager): Unit =
    val output = use(ZipOutputStream(Files.newOutputStream(target)))
    entries.distinctBy((name, _) => name).foreach { (name, read) =>
      output.putNextEntry(ZipEntry(name))
      output.write(read())
      output.closeEntry()
    }

  private def isClass(name: String): Boolean =
    name.endsWith(".class") && !name.startsWith("META-INF/")

  private def classFilesUnder(directory: Path): List[Path] =
    Using.resource(Files.walk(directory))(
      _.iterator.asScala.filter(file => isClass(file.getFileName.toString)).toList.sorted
    )
