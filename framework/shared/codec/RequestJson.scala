package marcel.codec

import io.circe.{Decoder, Error as JsonError, Json, ParsingFailure}
import io.circe.parser

/** Reads the JSON a client sends, nested at most `MaxLevels` deep. */
private[marcel] object RequestJson:

  val MaxLevels: Int = 256

  def parse(text: String): Either[ParsingFailure, Json] =
    parser.parse(text).flatMap(withinLimit)

  def decode[T: Decoder](text: String): Either[JsonError, T] =
    parse(text).flatMap(_.as[T])

  def withinLimit(json: Json): Either[ParsingFailure, Json] =
    Either.cond(
      !isNestedBeyond(json, MaxLevels),
      json,
      ParsingFailure(s"JSON nested deeper than $MaxLevels levels", null)
    )

  private def isNestedBeyond(json: Json, levels: Int): Boolean =
    json.arrayOrObject(
      false,
      items => levels == 0 || items.exists(isNestedBeyond(_, levels - 1)),
      fields => levels == 0 || fields.values.exists(isNestedBeyond(_, levels - 1))
    )
