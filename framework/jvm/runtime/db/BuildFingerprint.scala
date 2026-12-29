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
import java.util.jar.JarFile
import java.util.zip.ZipException
import scala.collection.concurrent.TrieMap
import scala.jdk.CollectionConverters.*
import scala.util.Using

/** `build` differs between two builds of an app when anything on their class path differs.
  * `libraries` differs when the JVM or the code of [[BuildFingerprint.LibraryPackages]] does, and
  * `code` holds what [[AppCode.reachedFrom]] tells of some classes.
  */
private[marcel] final case class BuildFingerprint(
    build: Digest[Digest.Code],
    libraries: Digest[Digest.Libraries],
    code: Map[Class[?], Digest[Digest.Code]] = Map.empty
):
  /** Differs when an instance of `root` can do something else. Where its code does not tell, any
    * other build counts as different.
    */
  def codeFrom(root: Class[?]): Digest[Digest.Code] = code.getOrElse(root, build)

private[marcel] object BuildFingerprint:
  /** The framework and the libraries that read and write rows with it. */
  val LibraryPackages: List[String] = List("marcel/", "scala/", "cats/", "io/circe/")

  /** Why nothing tells one build of the running app from another. */
  enum Unavailable:
    case ClassesNotOnClassPath
    case ChangedSinceStart(path: Path)
    case Unreadable(error: Throwable)

  /** With the code that `roots` reach. */
  def ofRunningApp(roots: Set[Class[?]]): IO[Either[Unavailable, BuildFingerprint]] =
    IO.blocking(ofThisProcess.getOrElseUpdate(roots, thisClassPath.flatMap(withCode(_, roots))))

  // Hashing the class path reads every file, so all runtimes share one result.
  private lazy val thisClassPath: Either[Unavailable, (ClassPath, BuildFingerprint)] =
    val entries = System.getProperty("java.class.path").split(File.pathSeparator).toList
    val startedAt = Instant.ofEpochMilli(ManagementFactory.getRuntimeMXBean.getStartTime)
    val source = Option(getClass.getProtectionDomain.getCodeSource)
    fingerprinted(entries, startedAt, source.flatMap(code => Option(code.getLocation)))

  // Mutable because the roots are known only once a runtime starts.
  private val ofThisProcess =
    TrieMap.empty[Set[Class[?]], Either[Unavailable, BuildFingerprint]]

  /** Left unless `source` is on the class path and nothing on it changed after `startedAt`. */
  private[marcel] def ofClassPath(
      entries: List[String],
      startedAt: Instant,
      source: Option[URL],
      roots: Set[Class[?]] = Set.empty
  ): Either[Unavailable, BuildFingerprint] =
    fingerprinted(entries, startedAt, source).flatMap(withCode(_, roots))

  private final case class ClassPath(entries: List[Path], startedAt: Instant):
    // Left when `read` could have seen a file of a later build.
    def readUnchanged[A](read: => A): Either[Unavailable, A] =
      val result = read
      entries
        .flatMap(entry => linksTo(entry) ++ pathsBelow(entry).flatMap(withTarget))
        .find(changedAt(_).toInstant.isAfter(startedAt))
        .map(Unavailable.ChangedSinceStart(_))
        .toLeft(result)

  private def fingerprinted(
      entries: List[String],
      startedAt: Instant,
      source: Option[URL]
  ): Either[Unavailable, (ClassPath, BuildFingerprint)] =
    orUnreadable {
      val classPath = ClassPath(withManifestEntries(entries.map(Path.of(_))), startedAt)
      val sourceFile = source.map(url => Path.of(url.toURI).toRealPath())
      if !sourceFile.exists(file => classPath.entries.exists(isSameFile(_, file))) then
        Left(Unavailable.ClassesNotOnClassPath)
      else classPath.readUnchanged(of(classPath.entries)).map(classPath -> _)
    }

  private def withCode(
      read: (ClassPath, BuildFingerprint),
      roots: Set[Class[?]]
  ): Either[Unavailable, BuildFingerprint] =
    val (classPath, fingerprint) = read
    orUnreadable(
      classPath
        .readUnchanged(AppCode.reachedFrom(roots, getClass.getClassLoader))
        .map(code => fingerprint.copy(code = code))
    )

  private def orUnreadable[A](read: => Either[Unavailable, A]): Either[Unavailable, A] =
    Either.catchNonFatal(read).leftMap(Unavailable.Unreadable(_)).flatten

  /** Equal for equal files in equal order, wherever they are. */
  def of(entries: List[Path]): BuildFingerprint =
    val build = Digest.fedBy[Digest.Code] { digest =>
      addText(digest, Runtime.version.toString)
      entries.foreach { entry =>
        addText(digest, "entry")
        filesBelow(entry).foreach { file =>
          addText(digest, entry.relativize(file).toString)
          addText(digest, Files.size(file).toString)
          Using.resource(DigestInputStream(Files.newInputStream(file), digest))(
            _.transferTo(OutputStream.nullOutputStream()): Unit
          )
        }
      }
    }
    BuildFingerprint(build, librariesIn(entries))

  private def addText(digest: MessageDigest, text: String): Unit =
    digest.update(s"$text\u0000".getBytes("UTF-8"))

  private def librariesIn(entries: List[Path]): Digest[Digest.Libraries] =
    Digest.fedBy { digest =>
      addText(digest, Runtime.version.toString)
      entries.foreach { entry =>
        if Files.isDirectory(entry) then
          filesBelow(entry)
            .map(file => entry.relativize(file).toString.replace(File.separatorChar, '/') -> file)
            .filter((name, _) => isLibrary(name))
            .foreach { (name, file) =>
              addText(digest, name)
              digest.update(Files.readAllBytes(file))
            }
        else checksumsIn(entry).foreach((name, checksum) => addText(digest, s"$name $checksum"))
      }
    }

  /** Whether the code of `file`, a path on the class path, counts with the libraries. */
  def isLibrary(file: String): Boolean = LibraryPackages.exists(file.startsWith)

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
