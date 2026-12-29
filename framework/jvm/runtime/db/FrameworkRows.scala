package marcel.runtime.db

import marcel.core.EntityName

import io.circe.Codec
import io.circe.parser.decode

import java.nio.charset.StandardCharsets.UTF_8
import scala.util.Using

/** What the framework and its libraries store for a fixed log of samples, on one Java version.
  * `samples` has a digest for each entity in that log. Two versions of the framework with equal
  * digests are taken to store the same rows for the log of any app.
  */
private[marcel] final case class FrameworkRows(
    javaVersion: Int,
    samples: Map[EntityName, Digest[Digest.Rows]]
) derives Codec.AsObject:
  /** Whether these versions store every sample of `earlier` as it did. What another sample shows,
    * `earlier` either could not store or stored alike.
    */
  def canGoOnFrom(earlier: FrameworkRows): Boolean =
    javaVersion == earlier.javaVersion &&
      earlier.samples.forall((entity, digest) => samples.get(entity).contains(digest))

private[marcel] object FrameworkRows:
  /** Written by `generate-row-samples.sh`. */
  val SamplesResource = "marcel-rows/samples.json"

  lazy val ofThisJvm: FrameworkRows =
    val file = Option(getClass.getClassLoader.getResourceAsStream(SamplesResource))
      .getOrElse(throw IllegalStateException(s"the framework jar lacks $SamplesResource"))
    val text = Using.resource(file)(open => String(open.readAllBytes(), UTF_8))
    decode[Map[EntityName, Digest[Digest.Rows]]](text).fold(
      error => throw IllegalStateException(s"$SamplesResource is invalid", error),
      FrameworkRows(Runtime.version.feature, _)
    )
