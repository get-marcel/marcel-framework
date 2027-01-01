package marcel.entity

import io.circe.Json

private[marcel] object EncodedValue:
  /** Whether `left` and `right` encode one value, as two orders of a `Set` do. */
  def areSame[B](left: Json, right: Json)(decode: Json => Either[?, B]): Boolean =
    left == right || decode(left).toOption.zip(decode(right).toOption).exists(_ == _)
