package marcel.runtime.db

import cats.effect.IO
import cats.syntax.either.*

import java.io.{File, OutputStream}
import java.nio.file.{Files, Path}
import java.security.{DigestInputStream, MessageDigest}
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
  /** The fingerprint of the running app, or None when its classes come from elsewhere than files on
    * the class path.
    */
  val ofRunningApp: IO[Option[BuildFingerprint]] = IO.blocking(running)

  // The class path of a process never changes, and hashing it reads every file.
  private lazy val running: Option[BuildFingerprint] =
    val entries = withManifestEntries(
      System.getProperty("java.class.path").split(File.pathSeparator).toList.map(Path.of(_))
    )
    val ownSource = Option(getClass.getProtectionDomain.getCodeSource)
      .map(source => Path.of(source.getLocation.toURI).toRealPath())
    Option.when(ownSource.exists(source => entries.exists(isSameFile(_, source))))(of(entries))

  /** Hashes each jar, and each file below a directory, in class path order. */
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
    if Files.isDirectory(entry) then
      Using.resource(Files.walk(entry))(
        _.iterator.asScala.filter(Files.isRegularFile(_)).toList.sortBy(_.toString)
      )
    else List(entry).filter(Files.isRegularFile(_))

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
