package marcel.native

import marcel.forms.*

private[marcel] enum NativeRejection:
  case Missing
  case TooShort(minimum: Int)
  case TooLong(maximum: Int)
  case Format
  case Unmodeled

  def atField(field: String): ValidationError.Field =
    this match
      case Missing => ValidationError.Field(field, ValidationCode.RequiredFieldMissing)
      case TooShort(minimum) =>
        val code = ValidationCode.MinLength
        ValidationError.Field(field, code, code.args("min" -> minimum))
      case TooLong(maximum) =>
        val code = ValidationCode.MaxLength
        ValidationError.Field(field, code, code.args("max" -> maximum))
      case Format => ValidationError.Field(field, ValidationCode.InvalidFormat)
      case Unmodeled => ValidationError.Field(field, ValidationCode.TypeMismatch)
