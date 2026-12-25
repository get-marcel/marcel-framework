package marcel.sync

import io.circe.{Decoder, Encoder}

// Encode as text to preserve JavaScript precision.
private[marcel] opaque type PublishedRevision = BigInt

private[marcel] object PublishedRevision:
  val zero: PublishedRevision = BigInt(0)
  given Encoder[PublishedRevision] = Encoder.encodeString.contramap(_.toString)
  given Decoder[PublishedRevision] = Decoder.decodeString.emap(value =>
    if value.nonEmpty && value.forall(character => character >= '0' && character <= '9') then
      Right(BigInt(value))
    else Left("expected an unsigned decimal publication revision")
  )
  extension (revision: PublishedRevision)
    def next: PublishedRevision = revision + 1
    def compare(other: PublishedRevision): Int = revision.compare(other)

// Revisions from different runtime lifetimes are unordered.
private[marcel] final case class PublishedPosition(incarnation: String, revision: PublishedRevision)
    derives Encoder.AsObject,
      Decoder

private[marcel] object PublishedPosition:
  def compare(left: PublishedPosition, right: PublishedPosition): Option[Int] =
    Option.when(left.incarnation == right.incarnation)(left.revision.compare(right.revision))

private[marcel] final case class PublicationSpan(
    basePosition: PublishedPosition,
    position: PublishedPosition
)
