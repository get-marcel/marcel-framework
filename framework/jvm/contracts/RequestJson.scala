package marcel.contracts

import cats.effect.IO
import io.circe.{Decoder, Json, ParsingFailure}
import io.circe.parser
import org.http4s.{
  DecodeResult,
  EntityDecoder,
  InvalidMessageBodyFailure,
  MalformedMessageBodyFailure
}
import org.http4s.circe.jsonDecoder

/** Reads the JSON a client sends, nested at most `MaxLevels` deep. */
private[marcel] object RequestJson:

  // Keep well below the 1000 levels that SQLite's JSON functions read.
  val MaxLevels: Int = 256

  private val TooDeep = s"JSON nested deeper than $MaxLevels levels"

  def parse(text: String): Either[ParsingFailure, Json] =
    parser
      .parse(text)
      .filterOrElse(!isNestedBeyond(_, MaxLevels), ParsingFailure(TooDeep, null))

  def decode[T: Decoder](text: String): Either[io.circe.Error, T] =
    parse(text).flatMap(_.as[T])

  given entityDecoder[T: Decoder]: EntityDecoder[IO, T] =
    jsonDecoder[IO].flatMapR(json =>
      if isNestedBeyond(json, MaxLevels) then
        DecodeResult.failureT(MalformedMessageBodyFailure(TooDeep))
      else
        json
          .as[T]
          .fold(
            failure =>
              DecodeResult.failureT(
                InvalidMessageBodyFailure(s"Could not decode JSON: $json", Some(failure))
              ),
            DecodeResult.successT(_)
          )
    )

  private def isNestedBeyond(json: Json, levels: Int): Boolean =
    json.arrayOrObject(
      false,
      items => levels == 0 || items.exists(isNestedBeyond(_, levels - 1)),
      fields => levels == 0 || fields.values.exists(isNestedBeyond(_, levels - 1))
    )
