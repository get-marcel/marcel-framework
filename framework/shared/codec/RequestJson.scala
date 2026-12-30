package marcel.codec

import io.circe.{Decoder, Error as JsonError, Json, ParsingFailure}
import io.circe.parser

/** Reads the JSON a client sends, nested at most `MaxLevels` deep. */
private[marcel] object RequestJson:

  val MaxLevels: Int = 256

  def parse(text: String): Either[ParsingFailure, Json] =
    parser.parse(text).filterOrElse(isWithinLimit, nestedTooDeep)

  def decode[T: Decoder](text: String): Either[JsonError, T] =
    parse(text).flatMap(_.as[T])

  def isWithinLimit(json: Json): Boolean = isNestedWithin(json, MaxLevels)

  private def nestedTooDeep: ParsingFailure =
    val message = s"JSON nested deeper than $MaxLevels levels"
    ParsingFailure(message, IllegalArgumentException(message))

  private def isNestedWithin(json: Json, levels: Int): Boolean =
    json.arrayOrObject(
      true,
      items => levels > 0 && items.forall(isNestedWithin(_, levels - 1)),
      fields => levels > 0 && fields.values.forall(isNestedWithin(_, levels - 1))
    )
