package marcel.read

import marcel.codec.EpochMillis

import io.circe.Encoder

import java.time.Instant
import scala.annotation.publicInBinary

/** A present value of a stored field that is not nested JSON, as a table column holds it: a Boolean
  * is the integer 1 or 0.
  */
enum StoredScalar:
  case Text(value: String)
  case Integer(value: Long)
  case Real(value: Double)

// None means that no stored field can equal the value.
object StoredScalar:

  @publicInBinary private[marcel] def of(flag: Boolean): StoredScalar =
    Integer(if flag then 1 else 0)

  @publicInBinary private[marcel] def ofDouble(value: Double): Option[StoredScalar] =
    Option.when(value.isFinite)(Real(value))

  @publicInBinary private[marcel] def ofInstant(value: Instant): Option[StoredScalar] =
    Option.when(EpochMillis.isStorable(value))(Integer(value.toEpochMilli))

  // A Double loses precision here; convert it with ofDouble.
  @publicInBinary private[marcel] def encoded[V](encoder: Encoder[V])(
      value: V
  ): Option[StoredScalar] =
    val json = encoder(value)
    def notScalar = throw IllegalArgumentException(
      s"A database filter compares text, numbers and Booleans, but a primitive's encoder wrote " +
        s"JSON of type ${json.name}. Filter in memory with `.all.filter(...)`."
    )
    json.fold(
      notScalar,
      flag => Some(of(flag)),
      number => number.toLong.map(Integer(_)).orElse(ofDouble(number.toDouble)),
      text => Some(Text(text)),
      _ => notScalar,
      _ => notScalar
    )
