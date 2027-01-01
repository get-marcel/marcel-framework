package marcel.codec

import io.circe.Json

import scala.annotation.tailrec

private[marcel] object JsonNesting:
  /** Whether `json` has at most `levels` arrays and objects inside each other, itself included. */
  def isWithin(json: Json, levels: Int): Boolean =
    // A client can nest JSON deeper than a stack can follow.
    @tailrec
    def areWithin(values: Iterable[Json], levels: Int): Boolean =
      val containers = values.filter(value => value.isArray || value.isObject)
      containers.isEmpty || levels > 0 && areWithin(
        containers.flatMap(_.arrayOrObject(Nil, identity, _.values)),
        levels - 1
      )
    areWithin(List(json), levels)
