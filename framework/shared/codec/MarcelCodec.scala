package marcel.codec

import cats.syntax.all.*
import io.circe.derivation.ConfiguredCodec
import io.circe.{Codec, Decoder, Encoder, HCursor, Json, JsonObject}

import java.time.Instant
import scala.concurrent.duration.FiniteDuration

/** Replaces `derives Codec.AsObject` for entity case classes, command-arg case classes, and any
  * other framework-aware data shape. Identical to `Codec.AsObject` on the wire, except that
  * `Instant` fields are JSON numbers (epoch millis), matching `FieldDef.DateTime`.
  *
  * This is the SAFE codec — apps should always `derives MarcelCodec`, never `derives
  * Codec.AsObject` directly. Using `Codec.AsObject` with an `Instant` field is a known footgun (the
  * entity passes compile but fails `EntitySchemaCheck` at boot).
  *
  * Subtyping: `MarcelCodec[A] <: Codec.AsObject[A] <: Encoder[A] / Decoder[A]`. The given placed in
  * the companion by `derives MarcelCodec` satisfies any `summon[Encoder[A]]`, `summon[Decoder[A]]`,
  * or `summon[Codec.AsObject[A]]` in scope. No follow-up given declarations needed.
  */
trait MarcelCodec[A] extends Codec.AsObject[A]

object MarcelCodec:

  /** Concrete wrapper class. Defining the subtype here (not as an anonymous class inside the inline
    * `derived` body) avoids "new anonymous class will be duplicated at each inline site" warnings
    * and keeps generated code small — `derived` just news up one of these per case class with the
    * underlying circe codec captured.
    */
  final class Impl[A](underlying: Codec.AsObject[A]) extends MarcelCodec[A]:
    def apply(c: HCursor): Decoder.Result[A] = underlying(c)
    def encodeObject(a: A): JsonObject = underlying.encodeObject(a)

    /** Decodes only `fields` of a record, each to its encoded form. */
    private[marcel] def partial(fields: List[String]): Option[Decoder[JsonObject]] =
      underlying match
        case whole: ConfiguredCodec[A] =>
          val parts = whole.elemLabels
            .zip(whole.elemDecoders.zip(whole.elemEncoders))
            .collect {
              case (name, (decoder, encoder)) if fields.contains(name) =>
                name -> restating(decoder, encoder)
            }
          Some(
            Decoder.instance(record =>
              parts
                .traverse((name, part) => part.tryDecode(record.downField(name)).map(name -> _))
                .map(JsonObject.fromIterable)
            )
          )
        case _ => None

    private def restating[B](decoder: Decoder[B], encoder: Encoder[?]): Decoder[Json] =
      // A derived codec lists the encoder and the decoder of one field at one index.
      decoder.map(encoder.asInstanceOf[Encoder[B]](_))

  /** Derives a circe object codec that encodes `Instant` as epoch milliseconds. */
  inline def derived[A](using m: scala.deriving.Mirror.Of[A]): MarcelCodec[A] =
    import EpochMillis.given
    new Impl[A](Codec.AsObject.derived[A])

/** `Instant` as a JSON number of epoch milliseconds, the form the log, snapshots and wire use for
  * every point in time. Every instant the framework stores, commits in an event, hands a command
  * handler or reads from the live clock is millisecond-precise, so it compares exactly with a
  * stored one. Import `EpochMillis.given` where a hand-written codec handles `Instant`.
  */
object EpochMillis:
  given instantEncoder: Encoder[Instant] = Encoder.encodeLong.contramap(_.toEpochMilli)
  given instantDecoder: Decoder[Instant] = Decoder.decodeLong.map(Instant.ofEpochMilli)

  private[marcel] val Earliest: Instant = Instant.ofEpochMilli(Long.MinValue)
  private[marcel] val Latest: Instant = Instant.ofEpochMilli(Long.MaxValue)

  /** The instant its stored form keeps: `instant` truncated to the millisecond. */
  private[marcel] def storable(instant: Instant): Instant =
    Instant.ofEpochMilli(instant.toEpochMilli)

  /** Whether the stored form keeps `instant` exactly. */
  private[marcel] def isStorable(instant: Instant): Boolean =
    !instant.isBefore(Earliest) && !instant.isAfter(Latest) && storable(instant) == instant

  /** `base` moved by `by`, saturating at [[Earliest]] and [[Latest]]. */
  private[marcel] def plusSaturating(base: Instant, by: FiniteDuration): Instant =
    val baseMillis = base.toEpochMilli
    val millis = by.toMillis
    if millis > 0L && baseMillis > Long.MaxValue - millis then Latest
    else if millis < 0L && baseMillis < Long.MinValue - millis then Earliest
    else Instant.ofEpochMilli(baseMillis + millis)
