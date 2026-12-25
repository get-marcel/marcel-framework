package marcel.cli.inspection.tasty

import marcel.cli.naming.*

/** The `OperationError` member an error code is declared as. */
enum OperationErrorVariant(val member: String) extends KebabWireName:
  case Field extends OperationErrorVariant("Field")
  case Form extends OperationErrorVariant("Form")
  case Reference extends OperationErrorVariant("Reference")
  case Permission extends OperationErrorVariant("Permission")
  case Conflict extends OperationErrorVariant("Conflict")

object OperationErrorVariant extends KebabWireNameCodecs[OperationErrorVariant]
