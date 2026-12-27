package marcel.server

import java.io.File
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
  * The class path is what the views compiled against. Classes the server jar has too are left out:
  * views use the server's, so a row means the same on both sides.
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
      val output = use(ZipOutputStream(Files.newOutputStream(target)))
      def entriesOf(jar: ZipFile): Iterator[(String, () => Array[Byte])] =
        jar.entries.asScala
          .filterNot(_.isDirectory)
          .map(entry => entry.getName -> (() => jar.getInputStream(entry).readAllBytes()))

      val serverEntries =
        entriesOf(server).filterNot((name, _) => name.startsWith(ViewsLoader.Root))
      val viewEntries = classFilesUnder(viewClasses).iterator.map(file =>
        viewClasses.relativize(file).asScala.mkString("/") -> (() => Files.readAllBytes(file))
      )
      val libraryEntries = libraries.iterator
        .filter(library => Files.isRegularFile(library) && !Files.isSameFile(library, serverJar))
        .flatMap(library => entriesOf(use(ZipFile(library.toFile))))
        .filter((name, _) => isClass(name) && server.getEntry(name) == null)
      (serverEntries ++ (viewEntries ++ libraryEntries).map((name, read) =>
        (ViewsLoader.Root + name) -> read
      )).distinctBy((name, _) => name)
        .foreach { (name, read) =>
          output.putNextEntry(ZipEntry(name))
          output.write(read())
          output.closeEntry()
        }
    }.get

  private def isClass(name: String): Boolean =
    name.endsWith(".class") && !name.startsWith("META-INF/")

  private def classFilesUnder(directory: Path): List[Path] =
    Using.resource(Files.walk(directory))(
      _.iterator.asScala.filter(file => isClass(file.getFileName.toString)).toList.sorted
    )
