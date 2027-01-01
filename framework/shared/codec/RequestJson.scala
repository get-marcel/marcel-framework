package marcel.codec

import io.circe.{Decoder, Error as JsonError, Json, ParsingFailure}
import io.circe.parser

import scala.annotation.tailrec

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

  /** Whether `json` has at most `levels` arrays and objects inside each other, itself included. */
  def isNestedWithin(json: Json, levels: Int): Boolean =
    // A client can nest JSON deeper than a stack can follow.
    @tailrec
    def areWithin(values: Iterable[Json], levels: Int): Boolean =
      val containers = values.filter(value => value.isArray || value.isObject)
      containers.isEmpty || levels > 0 && areWithin(
        containers.flatMap(_.arrayOrObject(Nil, identity, _.values)),
        levels - 1
      )
    areWithin(List(json), levels)
