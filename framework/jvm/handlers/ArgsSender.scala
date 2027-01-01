package marcel.handlers

import io.circe.{CursorOp, DecodingFailure, Json}
import io.circe.DecodingFailure.Reason
import marcel.codec.ArgsSignature
import marcel.core.{CommandSpec, DefectCode, FrameworkErrors, OperationError}
import marcel.i18n.{FrameworkCopy, Message}
import marcel.server.OperationErrors

/** Who sent a command's arguments, which decides what it means when they cannot be read. */
private[marcel] enum ArgsSender:
  /** Code in this process, or an API client: whoever wrote it reads the error. */
  case Program

  /** A page of this app, with no signature when it is older than signatures. */
  case Page(signature: Option[ArgsSignature])

  /** Reads the arguments of `spec`. A page built from other arguments than these is asked to reload
    * when they cannot be read or when reading them would drop something it sent.
    */
  def read[A](argsJson: Json, spec: CommandSpec[?, ?, A, ?]): Either[OperationError, A] =
    reread(argsJson, spec).flatMap { args =>
      val unread =
        if isOutdatedFor(spec) then UnreadFields.of(argsJson, spec.argsEncoder(args)) else Nil
      Either.cond(
        unread.isEmpty,
        args,
        ArgsSender.outdated(s"no longer read: ${unread.mkString(", ")}")
      )
    }

  /** Reads arguments whose command is already saved, so nothing more can be dropped. */
  def reread[A](argsJson: Json, spec: CommandSpec[?, ?, A, ?]): Either[OperationError, A] =
    spec.argsDecoder
      .decodeJson(argsJson)
      .left
      .map(failure =>
        this match
          case Program => OperationErrors.fromDecodingFailure(failure)
          case _ if isOutdatedFor(spec) => ArgsSender.outdated(ArgsSender.described(failure))
          case _ => ArgsSender.fromCurrentPage(failure)
      )

  /** `refusal` of the raw arguments, or the request to reload when the page is outdated. */
  def explained(refusal: OperationError, spec: CommandSpec[?, ?, ?, ?]): OperationError =
    if isOutdatedFor(spec) then ArgsSender.outdated(refusal.diagnosticLine) else refusal

  private def isOutdatedFor(spec: CommandSpec[?, ?, ?, ?]): Boolean = this match
    case Program => false
    case Page(signature) => !signature.contains(spec.sensitiveArgFields.signature)

private[marcel] object ArgsSender:
  private def outdated(detail: String): OperationError =
    OperationError.Form(
      FrameworkErrors.OutdatedPage,
      Message(FrameworkCopy.pageOutdated),
      Some(detail)
    )

  // The page wrote these arguments with this very codec.
  private def fromCurrentPage(failure: DecodingFailure): OperationError =
    OperationErrors.fromDecodingFailure(failure) match
      case OperationError.Field(_, FrameworkErrors.InvalidArgs, _, _) =>
        OperationError.defect(DefectCode.InvalidArgs, described(failure))
      case refusal => refusal

  // Leaves the value out: it may be a secret, and this line is logged.
  private def described(failure: DecodingFailure): String =
    val path = CursorOp.opsToPath(failure.history).stripPrefix(".")
    val problem = failure.reason match
      case Reason.MissingField => "missing"
      case Reason.WrongTypeExpectation(expected, _) => s"expected $expected"
      case Reason.CustomReason(_) => "unreadable"
    s"${if path.isEmpty then "arguments" else path}: $problem"
