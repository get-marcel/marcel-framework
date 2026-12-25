package marcel.server

import marcel.core.*

import marcel.i18n.{Message, Messages}

private[marcel] object ClientFacingErrors:

  // A fixed message prevents failures from becoming a server-state oracle.
  val PublicMessage: Message = OperationError.defectMessage

  def internalError: MarcelError =
    MarcelError.Generic(FrameworkErrors.InternalError, Messages.source(PublicMessage))

  def describe(error: Throwable): String =
    s"${error.getClass.getSimpleName}: ${Option(error.getMessage).getOrElse("(no message)")}"
