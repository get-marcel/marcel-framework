package marcel.cli.contract.model

enum TemporalSpanError:
  case NotPositive(amount: Long)
  case ExceedsFiniteDuration(amount: Long, unit: TemporalUnit)

/** 1 to `TemporalUnit.maxFiniteAmount` of a unit; its millis fit a Long. */
opaque type TemporalSpan = (Long, TemporalUnit)

object TemporalSpan:
  def of(amount: Long, unit: TemporalUnit): Either[TemporalSpanError, TemporalSpan] =
    if amount < 1 then Left(TemporalSpanError.NotPositive(amount))
    else if amount > TemporalUnit.maxFiniteAmount(unit) then
      Left(TemporalSpanError.ExceedsFiniteDuration(amount, unit))
    else Right((amount, unit))

  extension (span: TemporalSpan)
    def amount: Long = span._1
    def unit: TemporalUnit = span._2
    def millis: Long = Math.multiplyExact(span._1, TemporalUnit.millis(span._2))
