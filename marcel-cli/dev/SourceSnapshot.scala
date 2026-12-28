package marcel.cli.dev

import io.circe.{Decoder, Encoder}
import marcel.cli.workspace.WorkspaceLayout
import marcel.runtime.publication.ShellAsset

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, NoSuchFileException, Path}
import java.security.MessageDigest
import java.util.HexFormat

/** Identifies the saved state of a set of files. */
opaque type Fingerprint = String

object Fingerprint:
  def of(files: Iterable[SourceFile]): Fingerprint =
    val listing = files.toList
      .sortBy(_.path)
      .map(file => s"${file.path}\t${file.modifiedAtMillis}\t${file.size}")
      .mkString("\n")
    HexFormat
      .of()
      .formatHex(
        MessageDigest.getInstance("SHA-256").digest(listing.getBytes(StandardCharsets.UTF_8))
      )

  given Encoder[Fingerprint] = Encoder.encodeString
  given Decoder[Fingerprint] = Decoder.decodeString
  given CanEqual[Fingerprint, Fingerprint] = CanEqual.derived

final case class SourceFile(path: String, modifiedAtMillis: Long, size: Long)

/** What `marcel dev` makes from the app's sources; each part rebuilds alone. */
enum BuildPart:
  case Server, Page, Style

  def reads(path: String): Boolean = this match
    case Server => path == WorkspaceLayout.ProjectFile || isUnder(path, "shared", "jvm")
    case Page => path == WorkspaceLayout.ProjectFile || isUnder(path, "shared", "js")
    case Style => path == BuildPart.StyleSource || isUnder(path, "shared", "js")

  private def isUnder(path: String, directories: String*): Boolean =
    directories.exists(directory => path.startsWith(s"$directory/"))

object BuildPart:
  val StyleSource = "app.css.src"

/** The files a running app is made from, as saved at one moment. */
final case class SourceSnapshot(files: List[SourceFile]):
  def fingerprint: Fingerprint = Fingerprint.of(files)

  def fingerprintOf(part: BuildPart): Fingerprint =
    Fingerprint.of(files.filter(file => part.reads(file.path)))

  def startupFingerprint: Fingerprint =
    Fingerprint.of(
      files.filter(file =>
        BuildPart.Server.reads(file.path) ||
          file.path.startsWith(SourceSnapshot.CatalogDirectory)
      )
    )

  /** The paths added, removed or saved between `previous` and this snapshot. */
  def changedSince(previous: SourceSnapshot): List[String] =
    val before = previous.files.toSet
    val after = files.toSet
    ((before -- after) ++ (after -- before)).map(_.path).toList.sorted

object SourceSnapshot:
  private val CompiledExtensions = List(".scala", ".java", ".sc")
  private val CatalogDirectory = "web/i18n/"
  private val CompiledDirectories = List("shared", "jvm", "js")
  private val RootFiles = List(WorkspaceLayout.ProjectFile, BuildPart.StyleSource)

  /** Built files an earlier build may have left in the app's `web/`. */
  val GeneratedWebFiles: Set[String] =
    val builtFiles = List(ShellAsset.AppJs.fileName, "app.js.map", ShellAsset.AppCss.fileName)
    (builtFiles ++ ShellAsset.values.map(_.brotliFileName)).map(WorkspaceLayout.webFile).toSet

  def read(workspace: WorkspaceLayout): SourceSnapshot =
    val compiled = CompiledDirectories
      .flatMap(directory => WorkspaceLayout.filesUnder(workspace.resolve(directory)))
      .filter(file => CompiledExtensions.exists(file.getFileName.toString.endsWith))
    val served = WorkspaceLayout.filesUnder(workspace.resolve("web"))
    val candidates = RootFiles.map(workspace.resolve) ++
      (compiled ++ served).filterNot(file => isEditorFile(file.getFileName.toString))
    SourceSnapshot(
      candidates
        .map(file => workspace.relativePath(file) -> file)
        .filterNot((path, _) => GeneratedWebFiles.contains(path))
        .flatMap(sourceFile)
    )

  private def isEditorFile(name: String): Boolean =
    name.startsWith(".") || name.startsWith("#") || name.endsWith("~")

  private def sourceFile(path: String, file: Path): Option[SourceFile] =
    try
      Option.when(Files.isRegularFile(file))(
        SourceFile(path, Files.getLastModifiedTime(file).toMillis, Files.size(file))
      )
    catch case _: NoSuchFileException => None
