package marcel.forms

import marcel.codec.*

/** Failures of local selection, reading, or supplied file content. */
enum FileInputError derives EnumCodec:
  case Missing, Reading, Unreadable, TooMany, InvalidContent

  def atField(field: String): ValidationError.Field = this match
    case Missing => ValidationError.Field(field, ValidationCode.RequiredFieldMissing)
    case Reading => ValidationError.Field(field, ValidationCode.FileReading)
    case Unreadable => ValidationError.Field(field, ValidationCode.FileUnreadable)
    case TooMany => ValidationError.Field(field, ValidationCode.FileSingleRequired)
    case InvalidContent => ValidationError.Field(field, ValidationCode.TypeMismatch)
