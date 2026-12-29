package marcel.runtime.db

import marcel.core.EntityName

import io.circe.{Codec, Error}
import io.circe.parser.decode

import java.nio.charset.StandardCharsets.UTF_8
import scala.util.Using

/** What the framework and its libraries store for a fixed log of samples, on one Java version, with
  * the digests of each entity in that log.
  */
private[marcel] final case class FrameworkRows(
    javaVersion: Int,
    digests: Map[EntityName, FrameworkRows.SampleDigests]
) derives Codec.AsObject:
  /** Whether tables that `earlier` computed hold what this framework stores. A sample that
    * `earlier` lacks tells so only while it is stored as when it was added.
    */
  def canGoOnFrom(earlier: FrameworkRows): Boolean =
    javaVersion == earlier.javaVersion &&
      earlier.digests.keySet.subsetOf(digests.keySet) &&
      digests.forall((entity, digest) =>
        digest.current == earlier.digests.get(entity).fold(digest.first)(_.current)
      )

private[marcel] object FrameworkRows:
  /** `first` is what the framework stored for a sample when the sample was added. */
  final case class SampleDigests(first: Digest[Digest.Rows], current: Digest[Digest.Rows])
      derives Codec.AsObject

  /** Written by `generate-row-samples.sh`. */
  val SamplesResource = "marcel-rows/samples.json"

  lazy val ofThisJvm: FrameworkRows =
    val file = Option(getClass.getClassLoader.getResourceAsStream(SamplesResource))
      .getOrElse(throw IllegalStateException(s"the framework jar lacks $SamplesResource"))
    val text = Using.resource(file)(open => String(open.readAllBytes(), UTF_8))
    digestsIn(text).fold(
      error => throw IllegalStateException(s"$SamplesResource is invalid", error),
      FrameworkRows(Runtime.version.feature, _)
    )

  def digestsIn(samples: String): Either[Error, Map[EntityName, SampleDigests]] =
    decode[Map[EntityName, SampleDigests]](samples)
