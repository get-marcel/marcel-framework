package marcel.cli.workspace

import cats.syntax.all.*
import io.circe.{CursorOp, DecodingFailure, Json, ParsingFailure}
import marcel.cli.report.*

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, LinkOption, Path}
import java.security.MessageDigest
import scala.collection.immutable.VectorMap
import scala.jdk.CollectionConverters.*
import scala.util.matching.Regex
import scala.util.{Try, Using}

private[cli] opaque type Sha256Hex = String

private[cli] object Sha256Hex:
  private val Pattern: Regex = "[0-9a-f]{64}".r

  def parse(raw: String): Option[Sha256Hex] = Option.when(Pattern.matches(raw))(raw)

  def of(bytes: Array[Byte]): Sha256Hex =
    MessageDigest.getInstance("SHA-256").digest(bytes).map(byte => f"${byte & 0xff}%02x").mkString

  extension (hash: Sha256Hex) def text: String = hash

object AdversarialSuiteCheck:

  val Code = InspectionCode.AdversarialSuiteModified

  private val ManifestPath = WorkspaceLayout.BreakerManifestFile

  private val FrozenDirectoryName = "adversarial"

  private val FrozenRoots = List(SourceRoot.Test, SourceRoot.TestJs)

  private val FrozenDirectories = FrozenRoots.map(_.path(FrozenDirectoryName))

  private val Remedy =
    "The adversarial suite is not yours to change: restore the file exactly as the breaker " +
      "wrote it and make the app satisfy it instead."

  private enum ManifestFailure:
    case Unreadable(detail: String)
    case NotJson(detail: String)
    case NotAnObject
    case EntryNotHashed(relativePath: String)

  def inspect(workspace: WorkspaceLayout): List[Diagnostic] =
    val manifestFile = workspace.breakerManifest
    if !Files.isRegularFile(manifestFile) then Nil
    else
      readManifest(manifestFile) match
        case Left(failure) => List(diagnostic(ManifestPath, describeManifestFailure(failure)))
        case Right(hashByPath) =>
          val (walkIssues, entriesByDirectory) =
            FrozenDirectories.map(frozenEntries(workspace, _)).partitionMap(identity)
          val attestationIssues = hashByPath.toList
            .sortBy(_._1)
            .flatMap((relativePath, attested) =>
              attestedFileIssue(workspace, relativePath, attested)
            )
          val unattestedIssues = entriesByDirectory.flatten
            .filterNot(hashByPath.contains)
            .sorted
            .map(relativePath =>
              diagnostic(
                relativePath,
                "this entry sits in an adversarial test directory and the breaker never wrote it"
              )
            )
          walkIssues ++ attestationIssues ++ unattestedIssues

  private def attestedFileIssue(
      workspace: WorkspaceLayout,
      relativePath: String,
      attestedSha256: Sha256Hex
  ): Option[Diagnostic] =
    if !isUnderFrozenDirectory(relativePath) then
      Some(
        diagnostic(
          relativePath,
          s"the manifest attests a path outside ${FrozenDirectories.mkString(" and ")}"
        )
      )
    else
      val file = workspace.resolve(relativePath)
      if !Files.isRegularFile(file, LinkOption.NOFOLLOW_LINKS) then
        Some(
          diagnostic(
            relativePath,
            "an adversarial test the breaker wrote is gone, or is no longer a regular file"
          )
        )
      else
        Try(Sha256Hex.of(Files.readAllBytes(file))).toEither match
          case Left(failure) =>
            Some(diagnostic(relativePath, s"it cannot be read: ${detailOf(failure)}"))
          case Right(currentSha256) =>
            Option.when(currentSha256 != attestedSha256)(
              diagnostic(
                relativePath,
                "an adversarial test no longer matches the content the breaker handed off"
              ).copy(
                expected = Some(Json.fromString(attestedSha256.text)),
                actual = Some(Json.fromString(currentSha256.text))
              )
            )

  private def frozenEntries(
      workspace: WorkspaceLayout,
      directory: String
  ): Either[Diagnostic, List[String]] =
    val root = workspace.resolve(directory)
    if !Files.exists(root, LinkOption.NOFOLLOW_LINKS) then Right(Nil)
    else if !Files.isDirectory(root, LinkOption.NOFOLLOW_LINKS) then
      Left(diagnostic(directory, "an adversarial test directory is no longer a directory"))
    else
      Try(entriesUnder(root)).toEither.left
        .map(failure =>
          diagnostic(
            directory,
            s"an adversarial test directory cannot be listed: ${detailOf(failure)}"
          )
        )
        .map(_.map(workspace.relativePath))

  private def entriesUnder(directory: Path): List[Path] =
    Using.resource(Files.list(directory))(_.iterator.asScala.toList.sorted).flatMap { entry =>
      if Files.isDirectory(entry, LinkOption.NOFOLLOW_LINKS) then entriesUnder(entry)
      else List(entry)
    }

  private def diagnostic(path: String, message: String): Diagnostic =
    Diagnostic(Code, path, message, hint = Some(Remedy))

  private def isUnderFrozenDirectory(relativePath: String): Boolean =
    FrozenRoots.exists(root => relativePath.startsWith(root.subdirectory(FrozenDirectoryName)))

  private def describeManifestFailure(failure: ManifestFailure): String =
    val reason = failure match
      case ManifestFailure.Unreadable(detail) => detail
      case ManifestFailure.NotJson(detail) => s"it is not JSON: $detail"
      case ManifestFailure.NotAnObject => "it is not a JSON object of path to sha256"
      case ManifestFailure.EntryNotHashed(relativePath) =>
        s"'$relativePath' does not carry a lowercase hex sha256"
    s"the breaker hand-off manifest cannot be read: $reason"

  private def readManifest(manifestFile: Path): Either[ManifestFailure, Map[String, Sha256Hex]] =
    for
      manifestText <- Try(Files.readString(manifestFile, StandardCharsets.UTF_8)).toEither.left
        .map(failure => ManifestFailure.Unreadable(detailOf(failure)))
      rawHashByPath <- io.circe.parser.decode[VectorMap[String, String]](manifestText).left.map {
        case failure: ParsingFailure => ManifestFailure.NotJson(failure.message)
        case failure: DecodingFailure =>
          failure.history.collectFirst { case CursorOp.DownField(path) => path } match
            case Some(path) => ManifestFailure.EntryNotHashed(path)
            case None => ManifestFailure.NotAnObject
      }
      entries <- rawHashByPath.toList.traverse { (relativePath, rawHash) =>
        Sha256Hex
          .parse(rawHash)
          .toRight(ManifestFailure.EntryNotHashed(relativePath))
          .map(relativePath -> _)
      }
    yield entries.toMap

  /** Some filesystem exceptions have no message. */
  private def detailOf(failure: Throwable): String =
    Option(failure.getMessage).getOrElse(failure.getClass.getName)
