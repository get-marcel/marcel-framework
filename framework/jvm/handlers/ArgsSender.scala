package marcel.handlers

import io.circe.{CursorOp, DecodingFailure, Json}
import io.circe.DecodingFailure.Reason
import marcel.codec.ArgsSignature
import marcel.core.{CommandSpec, DefectCode, FrameworkErrors, OperationError}
import marcel.i18n.{FrameworkCopy, Message}
import marcel.server.OperationErrors

private[marcel] enum ArgsSender:
  // Code in this process or an API client, whose author reads the error.
  case Program

  // `None`: a page older than signatures, or a command that has none.
  case Page(signature: Option[ArgsSignature])

  def read[A](argsJson: Json, spec: CommandSpec[?, ?, A, ?]): Either[OperationError, A] =
    readSaved(argsJson, spec).flatMap { args =>
      val unreadField =
        if isOutdatedFor(spec) then UnreadFields.firstIn(argsJson, spec.argsEncoder(args)) else None
      unreadField
        .map(field => ArgsSender.outdatedPageError(s"no longer read: $field"))
        .toLeft(args)
    }

  // The command is already saved, so a dropped field loses nothing more.
  def readSaved[A](argsJson: Json, spec: CommandSpec[?, ?, A, ?]): Either[OperationError, A] =
    spec.argsDecoder
      .decodeJson(argsJson)
      .left
      .map(failure =>
        this match
          case Program => OperationErrors.fromDecodingFailure(failure)
          case _ if isOutdatedFor(spec) =>
            ArgsSender.outdatedPageError(ArgsSender.unreadArgument(failure))
          case _ => ArgsSender.fromCurrentPage(failure)
      )

  def refusalOfRawArgs(refusal: OperationError, spec: CommandSpec[?, ?, ?, ?]): OperationError =
    if isOutdatedFor(spec) then ArgsSender.outdatedPageError(refusal.diagnosticLine) else refusal

  def hasOutdatedSignature(spec: CommandSpec[?, ?, ?, ?]): Boolean = this match
    case Program => false
    case Page(signature) => signature.isDefined && signature != spec.argsSignature

  // An unsigned page may be current, but refusing it beats losing a value.
  private def isOutdatedFor(spec: CommandSpec[?, ?, ?, ?]): Boolean =
    this == Page(None) || hasOutdatedSignature(spec)

private[marcel] object ArgsSender:
  private def outdatedPageError(detail: String): OperationError =
    OperationError.Form(
      FrameworkErrors.OutdatedPage,
      Message(FrameworkCopy.pageOutdated),
      Some(detail)
    )

  private def fromCurrentPage(failure: DecodingFailure): OperationError =
    OperationErrors.fromDecodingFailure(failure) match
      case OperationError.Field(_, FrameworkErrors.InvalidArgs, _, _) =>
        OperationError.defect(DefectCode.InvalidArgs, unreadArgument(failure))
      case refusal => refusal

  // Leaves the value out: it may be a secret, and this line is logged.
  private def unreadArgument(failure: DecodingFailure): String =
    val path = CursorOp.opsToPath(failure.history).stripPrefix(".")
    val problem = failure.reason match
      case Reason.MissingField => "missing"
      case Reason.WrongTypeExpectation(expected, _) => s"expected $expected"
      case Reason.CustomReason(_) => "unreadable"
    s"${if path.isEmpty then "arguments" else path}: $problem"
