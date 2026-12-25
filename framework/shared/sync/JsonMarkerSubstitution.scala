package marcel.sync

import io.circe.Json

/** The shared marker walk behind tempid sentinels and scenario refs. Markers occupy VALUE positions
  * only — object keys are never scanned or rewritten — and a matched node is replaced whole rather
  * than descended into.
  */
private[marcel] object JsonMarkerSubstitution:

  /** One id per matched node; walked together, the first marker to match a node wins. */
  enum Marker:
    case ObjectKey(key: String)

    case StringPrefix(prefix: String)

    /** Matches only ids already collected, so this shape never reports an unresolved id. */
    case StringAmong(ids: Set[String])

    def idOf(json: Json): Option[String] = this match
      case ObjectKey(key) => json.asObject.flatMap(_(key)).flatMap(_.asString)
      case StringPrefix(prefix) =>
        json.asString.filter(_.startsWith(prefix)).map(_.drop(prefix.length))
      case StringAmong(ids) => json.asString.filter(ids)

  /** The id of every marked node, in document order, repeats kept. */
  def collect(json: Json, markers: List[Marker]): List[String] =
    rewrite(json, markers, _ => None)._2

  /** The rewritten tree, plus the ids `resolve` did not answer for, in document order. An
    * unresolved node is left exactly as it was — the caller owns what unresolved means.
    */
  def rewrite(
      json: Json,
      markers: List[Marker],
      resolve: String => Option[Json]
  ): (Json, List[String]) =
    markers.iterator.flatMap(_.idOf(json)).nextOption() match
      case Some(markerId) =>
        resolve(markerId) match
          case Some(replacement) => (replacement, Nil)
          case None => (json, List(markerId))
      case None =>
        json.arrayOrObject(
          (json, Nil),
          values =>
            val rewrittenValues = values.map(rewrite(_, markers, resolve))
            (
              Json.fromValues(rewrittenValues.map(_._1)),
              rewrittenValues.toList.flatMap(_._2)
            )
          ,
          fields =>
            val rewrittenFields =
              fields.toList.map((key, value) => key -> rewrite(value, markers, resolve))
            (
              Json.fromFields(rewrittenFields.map((key, rewritten) => key -> rewritten._1)),
              rewrittenFields.flatMap((_, rewritten) => rewritten._2)
            )
        )
