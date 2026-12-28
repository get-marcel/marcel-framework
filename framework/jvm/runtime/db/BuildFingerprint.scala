package marcel.runtime.db

import cats.effect.IO
import cats.syntax.either.*

import java.io.{File, OutputStream}
import java.lang.management.ManagementFactory
import java.net.URL
import java.nio.file.attribute.FileTime
import java.nio.file.{FileVisitOption, Files, Path}
import java.security.{DigestInputStream, MessageDigest}
import java.time.Instant
import java.util.HexFormat
import java.util.jar.JarFile
import java.util.zip.ZipException
import scala.jdk.CollectionConverters.*
import scala.util.Using

/** Differs between two builds of an app when anything on their class path differs, so what one
  * build computed from the log holds for another with the same fingerprint.
  */
private[marcel] final case class BuildFingerprint(text: String)

private[marcel] object BuildFingerprint:
  /** Why nothing tells one build of the running app from another. */
  enum Unavailable:
    case ClassesNotOnClassPath
    case ChangedSinceStart(file: Path)
    case Unreadable(error: Throwable)

  val ofRunningApp: IO[Either[Unavailable, BuildFingerprint]] = IO.blocking(running)

  // The class path of a process never changes, and hashing it reads every file.
  private lazy val running: Either[Unavailable, BuildFingerprint] =
    val entries = System.getProperty("java.class.path").split(File.pathSeparator).toList
    val startedAt = Instant.ofEpochMilli(ManagementFactory.getRuntimeMXBean.getStartTime)
    val source = Option(getClass.getProtectionDomain.getCodeSource)
    ofClassPath(entries, startedAt, source.flatMap(code => Option(code.getLocation)))

  /** The fingerprint of a process that began at `startedAt` and runs classes from `source`. */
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
            .flatMap(filesBelow)
            .find(Files.getLastModifiedTime(_).compareTo(FileTime.from(startedAt)) > 0)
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
    BuildFingerprint(HexFormat.of.formatHex(digest.digest()))

  private def filesBelow(entry: Path): List[Path] =
    val found =
      if !Files.isDirectory(entry) then List(entry)
      else
        Using.resource(Files.walk(entry, FileVisitOption.FOLLOW_LINKS))(
          _.iterator.asScala.toList.sortBy(_.toString)
        )
    // The JVM also skips an entry that does not exist.
    found.filterNot(file => Files.isDirectory(file) || Files.notExists(file))

  private def isSameFile(entry: Path, source: Path): Boolean =
    Files.exists(entry) && entry.toRealPath() == source

  /** `entries` and the jars their manifests add to the class path. */
  private[marcel] def withManifestEntries(entries: List[Path]): List[Path] =
    def visit(pending: List[Path], found: Vector[Path]): List[Path] = pending match
      case Nil => found.toList
      case entry :: rest if found.contains(entry) => visit(rest, found)
      case entry :: rest => visit(manifestEntries(entry) ++ rest, found :+ entry)
    visit(entries.map(_.toAbsolutePath.normalize), Vector.empty)

  private def manifestEntries(entry: Path): List[Path] =
    if !Files.isRegularFile(entry) then Nil
    else
      // The JVM also skips a class path entry that is no archive.
      Either
        .catchOnly[ZipException](
          Using.resource(JarFile(entry.toFile))(jar => Option(jar.getManifest))
        )
        .toOption
        .flatten
        .flatMap(manifest => Option(manifest.getMainAttributes.getValue("Class-Path")))
        .toList
        .flatMap(_.split("\\s+"))
        .filter(_.nonEmpty)
        .map(relative => Path.of(entry.toUri.resolve(relative)).normalize)
