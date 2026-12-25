package marcel.cli.contract.model

import io.circe.{Decoder, Encoder}

/** Prose with a character outside Unicode separators, controls and formats. */
opaque type NonBlankText = String

object NonBlankText:
  private val BlankMessage = "contract prose cannot be blank"

  private val BlankCategories: Set[Int] = Set(
    Character.SPACE_SEPARATOR,
    Character.LINE_SEPARATOR,
    Character.PARAGRAPH_SEPARATOR,
    Character.CONTROL,
    Character.FORMAT
  ).map(_.toInt)

  def isBlank(raw: String): Boolean =
    raw.codePoints.allMatch(codePoint => BlankCategories(Character.getType(codePoint)))

  def parse(raw: String): Either[String, NonBlankText] =
    Either.cond(!isBlank(raw), raw, BlankMessage)

  private[cli] def unsafe(raw: String): NonBlankText =
    parse(raw).fold(message => throw IllegalArgumentException(message), identity)

  extension (text: NonBlankText) def value: String = text

  given Encoder[NonBlankText] = Encoder.encodeString.contramap(_.value)
  given Decoder[NonBlankText] = Decoder.decodeString.emap(parse)
