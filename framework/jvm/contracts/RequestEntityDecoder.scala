package marcel.contracts

import cats.effect.IO
import fs2.marcelbridge.StrictBody
import io.circe.Decoder
import io.circe.jawn.parseByteBuffer
import marcel.codec.RequestJson
import marcel.core.Exp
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
    val full = streamDecoder[T]
    if !Exp.on(Exp.Body) then full
    else
      new EntityDecoder[IO, T]:
        def consumes = full.consumes
        def decode(media: Media[IO], strict: Boolean) =
          val quick =
            if strict then None
            else
              StrictBody
                .of(media.body)
                .filter(_.nonEmpty)
                .flatMap(bytes => parseByteBuffer(bytes.toByteBuffer).toOption)
                .filter(RequestJson.isWithinLimit)
                .flatMap(_.as[T].toOption)
          // The full decoder words the failures.
          quick.fold(full.decode(media, strict))(DecodeResult.successT(_))

  private def streamDecoder[T: Decoder]: EntityDecoder[IO, T] =
    jsonDecoder[IO].flatMapR(json =>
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
    )
