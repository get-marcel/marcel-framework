package marcel.server

import io.circe.{Decoder, Encoder}

import java.io.InputStream
import java.nio.charset.StandardCharsets
import java.nio.file.Path
import java.util.zip.ZipFile
import scala.util.Using

sealed trait FrameworkVersion:
  def release: FrameworkVersion.Release
  def text: String

object FrameworkVersion:

  final case class Release(major: Int, minor: Int, patch: Int) extends FrameworkVersion:
    def release: Release = this
    def text: String = s"$major.$minor.$patch"

  final case class Dev(release: Release, sourceHash: SourceHash) extends FrameworkVersion:
    def text: String = s"${release.text}$DevMarker${sourceHash.value}"

  final case class SourceHash private (value: String)

  object SourceHash:
    private val Grammar = "[0-9a-f]{12}".r

    def parse(rawHash: String): Option[SourceHash] =
      Option.when(Grammar.matches(rawHash))(new SourceHash(rawHash))

  val ResourcePath: String = "marcel/framework-version.txt"

  private val DevMarker = "+dev."
  private val NumberGrammar = "(0|[1-9][0-9]*)"
  private val ReleaseGrammar = raw"$NumberGrammar\.$NumberGrammar\.$NumberGrammar".r
  private val DevGrammar = raw"($NumberGrammar\.$NumberGrammar\.$NumberGrammar)\+dev\.([0-9a-f]+)".r

  def parse(rawVersion: String): Option[FrameworkVersion] =
    rawVersion match
      case DevGrammar(releaseText, _, _, _, rawHash) =>
        for
          release <- parseRelease(releaseText)
          sourceHash <- SourceHash.parse(rawHash)
        yield Dev(release, sourceHash)
      case _ => parseRelease(rawVersion)

  def parseRelease(rawVersion: String): Option[Release] =
    rawVersion match
      case ReleaseGrammar(major, minor, patch) =>
        for
          majorNumber <- major.toIntOption
          minorNumber <- minor.toIntOption
          patchNumber <- patch.toIntOption
        yield Release(majorNumber, minorNumber, patchNumber)
      case _ => None

  /** Orders on the release part: two builds of one release compare equal. */
  given Ordering[FrameworkVersion] =
    Ordering.by(version => (version.release.major, version.release.minor, version.release.patch))

  given Encoder[FrameworkVersion] = Encoder.encodeString.contramap(_.text)

  given Decoder[FrameworkVersion] =
    Decoder.decodeString.emap(rawVersion =>
      parse(rawVersion).toRight(s"not a framework version: '$rawVersion'")
    )

  /** The version of the framework this process runs. */
  lazy val embedded: Option[FrameworkVersion] = readEmbedded(getClass.getClassLoader)

  /** None where no framework jar is loaded; throws on a malformed resource. */
  def readEmbedded(loader: ClassLoader): Option[FrameworkVersion] =
    Option(loader.getResourceAsStream(ResourcePath)).map(parseResource)

  /** None where the jar has no version resource; throws on a malformed one. */
  def readFromJar(jar: Path): Option[FrameworkVersion] =
    Using.resource(ZipFile(jar.toFile)) { zip =>
      Option(zip.getEntry(ResourcePath)).map(entry => parseResource(zip.getInputStream(entry)))
    }

  private def parseResource(stream: InputStream): FrameworkVersion =
    val resourceText =
      Using.resource(stream)(open => String(open.readAllBytes(), StandardCharsets.UTF_8))
    parse(resourceText.trim).getOrElse(
      throw IllegalStateException(s"$ResourcePath holds '$resourceText', not a framework version")
    )
