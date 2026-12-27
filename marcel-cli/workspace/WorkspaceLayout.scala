package marcel.cli.workspace

import marcel.i18n.Locale

import java.nio.charset.StandardCharsets
import java.nio.file.{
  AtomicMoveNotSupportedException,
  Files,
  LinkOption,
  NoSuchFileException,
  NotDirectoryException,
  Path,
  StandardCopyOption,
  StandardOpenOption
}
import java.util.UUID
import scala.jdk.CollectionConverters.*
import scala.util.Using

/** Where each file the CLI reads or writes sits in one app workspace. */
final case class WorkspaceLayout private (root: Path):
  import WorkspaceLayout.*

  def resolve(relativePath: String): Path = root.resolve(relativePath)

  /** A file under the root as the report names it, with `/` separators. */
  def relativePath(file: Path): String = WorkspaceLayout.relativePath(root, file)

  def hasProject: Boolean = Files.isRegularFile(resolve(ProjectFile))

  def appContract: Path = resolve(AppContractFile)

  /** The canonical AppContract, or the legacy document only when canonical is absent. */
  def appContractForRead: Path =
    preferredExisting(appContract, resolve(LegacyAppContractFile))

  /** The canonical translation, or its legacy companion only when canonical is absent. */
  def appContractTranslationFileForRead(locale: Locale): String =
    val canonical = appContractTranslationFile(locale)
    val legacy = legacyAppContractTranslationFile(locale)
    relativePath(preferredExisting(resolve(canonical), resolve(legacy)))

  def structuredRequirements: Path = resolve(StructuredRequirementsFile)

  def breakerManifest: Path = resolve(BreakerManifestFile)

  def sourceRoot(sourceRoot: SourceRoot): Path = resolve(sourceRoot.directory)

  def compileOutputs: Path = resolve(CompileOutputsDirectory)

  /** The `.scala` files under a source root, sorted by path. */
  def scalaSources(sourceRoot: SourceRoot): List[Path] =
    filesUnder(this.sourceRoot(sourceRoot)).filter(isScalaSource)

  def read(relativePath: String): Option[String] =
    val file = resolve(relativePath)
    Option.when(Files.isRegularFile(file))(Files.readString(file, StandardCharsets.UTF_8))

  /** Replaces the file whole, so a reader never sees it half written. */
  def write(relativePath: String, content: String): Unit =
    val file = resolve(relativePath)
    val _ = Files.createDirectories(file.getParent)
    // createTempFile would leave the file readable by its owner alone.
    val temporary = file.resolveSibling(s"${file.getFileName}.${UUID.randomUUID}.tmp")
    val _ =
      Files.writeString(temporary, content, StandardCharsets.UTF_8, StandardOpenOption.CREATE_NEW)
    try
      val _ = Files.move(
        temporary,
        file,
        StandardCopyOption.ATOMIC_MOVE,
        StandardCopyOption.REPLACE_EXISTING
      )
    catch
      case _: AtomicMoveNotSupportedException =>
        val _ = Files.move(temporary, file, StandardCopyOption.REPLACE_EXISTING)

  /** Prefer canonical unless it is conclusively absent and the legacy path exists. */
  private def preferredExisting(canonical: Path, legacy: Path): Path =
    if Files.notExists(canonical) && !Files.notExists(legacy) then legacy else canonical

object WorkspaceLayout:
  def apply(root: Path): WorkspaceLayout = new WorkspaceLayout(root.toAbsolutePath.normalize())

  val StudioDirectory: String = ".studio"
  val AppContractFile: String = s"$StudioDirectory/app-contract.json"
  val LegacyAppContractFile: String = s"$StudioDirectory/use-cases.json"
  val StructuredRequirementsFile: String = s"$StudioDirectory/structured-requirements.json"
  val BreakerManifestFile: String = s"$StudioDirectory/breaker-manifest.json"
  val ProjectFile: String = "project.scala"
  private val WebDirectory: String = "web"
  private val CompileOutputsDirectory: String = ".scala-build/marcel-contract"

  def appContractTranslationFile(locale: Locale): String =
    s"$StudioDirectory/app-contract.${locale.tag}.json"

  def legacyAppContractTranslationFile(locale: Locale): String =
    s"$StudioDirectory/use-cases.${locale.tag}.json"

  def webFile(name: String): String = s"$WebDirectory/$name"

  def appCatalogFile(locale: Locale): String = webFile(s"i18n/${locale.tag}.json")

  /** `file` as seen from `directory`, with `/` separators. */
  def relativePath(directory: Path, file: Path): String =
    directory.relativize(file).iterator.asScala.mkString("/")

  /** Every regular file under the directory, sorted by path; none if absent. A file removed during
    * the call may be missing, and never makes it fail.
    */
  def filesUnder(directory: Path): List[Path] =
    if !Files.isDirectory(directory, LinkOption.NOFOLLOW_LINKS) then Nil
    else unsortedFilesUnder(directory).sortBy(_.toString)

  private def unsortedFilesUnder(directory: Path): List[Path] =
    entriesOf(directory).flatMap { entry =>
      if Files.isDirectory(entry, LinkOption.NOFOLLOW_LINKS) then unsortedFilesUnder(entry)
      else if Files.isRegularFile(entry) then List(entry)
      else Nil
    }

  private def entriesOf(directory: Path): List[Path] =
    try Using.resource(Files.newDirectoryStream(directory))(_.asScala.toList)
    catch case _: NoSuchFileException | _: NotDirectoryException => Nil

  def isScalaSource(file: Path): Boolean = file.getFileName.toString.endsWith(".scala")
