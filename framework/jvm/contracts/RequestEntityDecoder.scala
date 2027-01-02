package marcel.contracts

import cats.effect.IO
import fs2.Chunk
import io.circe.jawn.JawnParser
import io.circe.{Decoder, Json}
import marcel.codec.RequestJson
import marcel.server.WholeBody
import org.http4s.{
  DecodeResult,
  EntityDecoder,
  InvalidMessageBodyFailure,
  MalformedMessageBodyFailure,
  Media
}
import org.http4s.circe.jsonDecoder

// Its failures must match those of http4s's circe decoder.
private[marcel] object RequestEntityDecoder:

  given requestEntityDecoder[T: Decoder]: EntityDecoder[IO, T] =
    val streamed = jsonDecoder[IO].flatMapR(decodeJson[T])
    new EntityDecoder[IO, T]:
      def consumes = streamed.consumes

      def decode(media: Media[IO], strict: Boolean): DecodeResult[IO, T] =
        // http4s words the failures, of the media type and of the syntax.
        Option
          .unless(strict)(media)
          .flatMap(WholeBody.of)
          .flatMap(parsed)
          .fold(streamed.decode(media, strict))(decodeJson[T])

  // Refuses a repeated key, as the http4s decoder does.
  private val parser = JawnParser(allowDuplicateKeys = false)

  private def parsed(bytes: Chunk[Byte]): Option[Json] =
    parser.parseByteBuffer(bytes.toByteBuffer).toOption

  private def decodeJson[T: Decoder](json: Json): DecodeResult[IO, T] =
    if !RequestJson.isWithinLimit(json) then
      DecodeResult.failureT(MalformedMessageBodyFailure("Invalid JSON"))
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
