package marcel.runtime.db

import cats.effect.IO
import cats.syntax.either.*

import java.io.{File, OutputStream}
import java.lang.management.ManagementFactory
import java.net.URL
import java.nio.file.attribute.FileTime
import java.nio.file.{FileVisitOption, Files, LinkOption, Path}
import java.security.{DigestInputStream, MessageDigest}
import java.time.Instant
import java.util.HexFormat
import java.util.jar.JarFile
import java.util.zip.ZipException
import scala.jdk.CollectionConverters.*
import scala.util.Using

/** `text` differs between two builds of an app when anything on their class path differs.
  * `libraries` differs when the JVM or the code of [[BuildFingerprint.LibraryPackages]] does.
  */
private[marcel] final case class BuildFingerprint(text: String, libraries: String)

private[marcel] object BuildFingerprint:
  /** The framework and the libraries that read and write rows with it. */
  val LibraryPackages: List[String] = List("marcel/", "scala/", "cats/", "io/circe/")

  /** Why nothing tells one build of the running app from another. */
  enum Unavailable:
    case ClassesNotOnClassPath
    case ChangedSinceStart(path: Path)
    case Unreadable(error: Throwable)

  val ofRunningApp: IO[Either[Unavailable, BuildFingerprint]] = IO.blocking(ofThisProcess)

  // The class path of a process never changes, and hashing it reads every file.
  private lazy val ofThisProcess: Either[Unavailable, BuildFingerprint] =
    val entries = System.getProperty("java.class.path").split(File.pathSeparator).toList
    val startedAt = Instant.ofEpochMilli(ManagementFactory.getRuntimeMXBean.getStartTime)
    val source = Option(getClass.getProtectionDomain.getCodeSource)
    ofClassPath(entries, startedAt, source.flatMap(code => Option(code.getLocation)))

  /** Left unless `source` is on the class path and nothing on it changed after `startedAt`. */
  private[marcel] def ofClassPath(
      entries: List[String],
      startedAt: Instant,
      source: Option[URL]
  ): Either[Unavailable, BuildFingerprint] =
    Either
      .catchNonFatal {
        val classPath = withManifestEntries(entries.map(Path.of(_)))
        val sourceFile = source.map(url => Path.of(url.toURI).toRealPath())
        if !sourceFile.exists(file => classPath.exists(isSameFile(_, file))) then
          Left(Unavailable.ClassesNotOnClassPath)
        else
          val fingerprint = of(classPath)
          classPath
            .flatMap(entry => linksTo(entry) ++ pathsBelow(entry).flatMap(withTarget))
            .find(changedAt(_).toInstant.isAfter(startedAt))
            .map(Unavailable.ChangedSinceStart(_))
            .toLeft(fingerprint)
      }
      .leftMap(Unavailable.Unreadable(_))
      .flatten

  /** Equal for equal files in equal order, wherever they are. */
  def of(entries: List[Path]): BuildFingerprint =
    val digest = MessageDigest.getInstance("SHA-256")
    def add(name: String): Unit = digest.update(s"$name\u0000".getBytes("UTF-8"))
    add(Runtime.version.toString)
    entries.foreach { entry =>
      add("entry")
      filesBelow(entry).foreach { file =>
        add(entry.relativize(file).toString)
        add(Files.size(file).toString)
        Using.resource(DigestInputStream(Files.newInputStream(file), digest))(
          _.transferTo(OutputStream.nullOutputStream()): Unit
        )
      }
    }
    BuildFingerprint(HexFormat.of.formatHex(digest.digest()), librariesIn(entries))

  private def librariesIn(entries: List[Path]): String =
    val digest = MessageDigest.getInstance("SHA-256")
    def add(name: String): Unit = digest.update(s"$name\u0000".getBytes("UTF-8"))
    add(Runtime.version.toString)
    entries.foreach { entry =>
      if Files.isDirectory(entry) then
        filesBelow(entry)
          .map(file => entry.relativize(file).toString.replace(File.separatorChar, '/') -> file)
          .filter((name, _) => isLibrary(name))
          .foreach { (name, file) =>
            add(name)
            digest.update(Files.readAllBytes(file))
          }
      else checksumsIn(entry).foreach((name, checksum) => add(s"$name $checksum"))
    }
    HexFormat.of.formatHex(digest.digest())

  private def isLibrary(name: String): Boolean = LibraryPackages.exists(name.startsWith)

  // The checksums an archive holds make reading its files again needless.
  private def checksumsIn(archive: Path): List[(String, String)] =
    orEmptyUnlessArchive(archive)(
      _.entries.asScala
        .filter(entry => !entry.isDirectory && isLibrary(entry.getName))
        .map(entry => entry.getName -> s"${entry.getCrc} ${entry.getSize}")
        .toList
        .sorted
    )

  private def orEmptyUnlessArchive[A](file: Path)(read: JarFile => List[A]): List[A] =
    if !Files.isRegularFile(file) then Nil
    else
      // The JVM also skips a class path entry that is no archive.
      Either
        .catchOnly[ZipException](Using.resource(JarFile(file.toFile))(read))
        .getOrElse(Nil)

  private def filesBelow(entry: Path): List[Path] =
    pathsBelow(entry).filterNot(Files.isDirectory(_))

  /** `entry` and everything in it, links followed. */
  private def pathsBelow(entry: Path): List[Path] =
    val paths =
      if !Files.isDirectory(entry) then List(entry)
      else
        Using.resource(Files.walk(entry, FileVisitOption.FOLLOW_LINKS))(
          _.iterator.asScala.toList.sortBy(_.toString)
        )
    // The JVM also skips an entry that does not exist.
    paths.filterNot(Files.notExists(_))

  private def linksTo(entry: Path): List[Path] =
    Iterator
      .iterate(entry.getParent)(_.getParent)
      .takeWhile(_ != null)
      .filter(Files.isSymbolicLink)
      .toList

  private def withTarget(path: Path): List[Path] =
    if Files.isSymbolicLink(path) then List(path, path.toRealPath()) else List(path)

  // A file that was moved or copied here can keep its modification time.
  private def changedAt(path: Path): FileTime =
    val times = "lastModifiedTime" ::
      Option
        .when(path.getFileSystem.supportedFileAttributeViews.contains("unix"))("unix:ctime")
        .toList
    times
      .map(Files.getAttribute(path, _, LinkOption.NOFOLLOW_LINKS))
      .collect { case time: FileTime => time }
      .max

  private def isSameFile(entry: Path, source: Path): Boolean =
    Files.exists(entry) && entry.toRealPath() == source

  private[marcel] def withManifestEntries(entries: List[Path]): List[Path] =
    def visit(pending: List[Path], found: Vector[Path]): List[Path] = pending match
      case Nil => found.toList
      case entry :: rest if found.contains(entry) => visit(rest, found)
      case entry :: rest => visit(manifestEntries(entry) ++ rest, found :+ entry)
    visit(entries.map(_.toAbsolutePath.normalize), Vector.empty)

  private def manifestEntries(entry: Path): List[Path] =
    orEmptyUnlessArchive(entry)(jar =>
      Option(jar.getManifest)
        .flatMap(manifest => Option(manifest.getMainAttributes.getValue("Class-Path")))
        .toList
        .flatMap(_.split("\\s+"))
        .filter(_.nonEmpty)
        .map(relative => Path.of(entry.toUri.resolve(relative)).normalize)
    )
