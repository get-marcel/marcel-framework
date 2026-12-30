package marcel.contracts

import cats.effect.IO
import io.circe.Decoder
import marcel.codec.RequestJson
import org.http4s.{
  DecodeResult,
  EntityDecoder,
  InvalidMessageBodyFailure,
  MalformedMessageBodyFailure
}
import org.http4s.circe.jsonDecoder

// Its failures must match those of http4s's circe decoder.
private[marcel] object RequestEntityDecoder:

  given requestEntityDecoder[T: Decoder]: EntityDecoder[IO, T] =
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
