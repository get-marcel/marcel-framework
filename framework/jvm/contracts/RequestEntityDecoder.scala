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

/** Decodes a request body that `RequestJson` accepts. */
private[marcel] object RequestEntityDecoder:

  given requestEntityDecoder[T: Decoder]: EntityDecoder[IO, T] =
    jsonDecoder[IO].flatMapR(body =>
      RequestJson
        .withinLimit(body)
        .fold(
          tooDeep => DecodeResult.failureT(MalformedMessageBodyFailure(tooDeep.message)),
          json =>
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
    )
