package marcel.server

import java.io.File
import java.nio.file.{Files, Path}
import java.util.zip.{ZipEntry, ZipFile, ZipInputStream, ZipOutputStream}
import scala.collection.mutable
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
      val written = mutable.Set.empty[String]
      def add(name: String, bytes: => Array[Byte]): Unit =
        if written.add(name) then
          output.putNextEntry(ZipEntry(name))
          output.write(bytes)
          output.closeEntry()

      server.entries.asScala
        .filterNot(entry => entry.isDirectory || entry.getName.startsWith(ViewsLoader.Root))
        .foreach(entry => add(entry.getName, server.getInputStream(entry).readAllBytes()))
      classFilesUnder(viewClasses)
        .foreach(file =>
          val name = viewClasses.relativize(file).asScala.mkString("/")
          add(ViewsLoader.Root + name, Files.readAllBytes(file))
        )
      libraries
        .filter(library => Files.isRegularFile(library) && !Files.isSameFile(library, serverJar))
        .foreach { library =>
          val entries = use(ZipInputStream(Files.newInputStream(library)))
          Iterator
            .continually(entries.getNextEntry)
            .takeWhile(_ != null)
            .map(_.getName)
            .filter(name => isClass(name) && server.getEntry(name) == null)
            .foreach(name => add(ViewsLoader.Root + name, entries.readAllBytes()))
        }
    }.get

  private def isClass(name: String): Boolean =
    name.endsWith(".class") && !name.startsWith("META-INF/")

  private def classFilesUnder(directory: Path): List[Path] =
    Using.resource(Files.walk(directory))(
      _.iterator.asScala.filter(file => isClass(file.getFileName.toString)).toList.sorted
    )
