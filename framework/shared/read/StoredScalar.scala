package marcel.read

import marcel.codec.EpochMillis

import io.circe.Encoder

import java.time.Instant

/** A present value of a stored field that is not nested JSON. */
enum StoredScalar:
  case Text(value: String)
  case Integer(value: Long)
  case Real(value: Double)
  case Bool(value: Boolean)

/** Each conversion answers `None` for a value that no stored field can equal. */
object StoredScalar:

  def ofDouble(value: Double): Option[StoredScalar] =
    Option.when(value.isFinite)(Real(value))

  def ofInstant(value: Instant): Option[StoredScalar] =
    Option.when(EpochMillis.isStorable(value))(Integer(value.toEpochMilli))

  /** The JSON scalar that `encoder` writes; a `Double` needs the exact [[ofDouble]]. */
  def encoded[V](encoder: Encoder[V])(value: V): Option[StoredScalar] =
    encoder(value).fold(
      None,
      flag => Some(Bool(flag)),
      number => number.toLong.map(Integer(_)).orElse(ofDouble(number.toDouble)),
      text => Some(Text(text)),
      _ => None,
      _ => None
    )
