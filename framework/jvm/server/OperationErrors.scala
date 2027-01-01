package marcel.server

import cats.effect.SyncIO
import io.circe.{Codec, CursorOp, Decoder, Encoder}
import io.circe.syntax.*
import marcel.codec.Codecs.given
import marcel.core.*
import marcel.forms.*
import marcel.values.*
import marcel.i18n.{FrameworkCopy, Message, Messages}
import org.typelevel.vault.Key

private[marcel] object OperationErrors:
  /** A custom decoder's machine code other than `INVALID_ARGS` keeps its code; any other failure
    * under no field is an [[OperationError.Defect]] of the caller that built the arguments.
    */
  def fromDecodingFailure(err: io.circe.DecodingFailure): OperationError =
    val field = err.history.collectFirst { case CursorOp.DownField(f) => f }
    if isMachineCode(err.message) && err.message != FrameworkErrors.InvalidArgs then
      val code = err.message
      field.fold(OperationError.Form(code, refusalMessage(code)))(name =>
        OperationError.Field(name, code, refusalMessage(code))
      )
    else
      val diagnostic = s"invalid args: ${err.message}"
      field.fold(OperationError.defect(DefectCode.InvalidArgs, diagnostic))(name =>
        OperationError.Field(
          name,
          FrameworkErrors.InvalidArgs,
          Message(FrameworkCopy.typeMismatch),
          Some(diagnostic)
        )
      )

  private def refusalMessage(code: String): Message =
    if code == HexColor.Code then ValidationCode.InvalidHexColor.message
    else if code == PhoneNumber.Code then ValidationCode.InvalidPhone.message
    else if code == YearWeek.Code then ValidationCode.InvalidWeek.message
    else Message(FrameworkCopy.typeMismatch)

  /** A bare machine code (e.g. `OWNER_NOT_FOUND`) that a custom decoder raised as the failure
    * message — passed through as the error code instead of being wrapped as a generic INVALID_ARGS.
    */
  private def isMachineCode(value: String): Boolean =
    value.matches("[A-Z][A-Z0-9_]*")

/** One rejected operation on the wire: the locale-independent [[OperationError]], never with a
  * defect's diagnostic, plus `text`, its message rendered for this request's language.
  *
  * The browser shell renders `message` itself (it holds the catalog and can re-render on a locale
  * switch), while a non-browser caller — a script, a webhook consumer, a `curl` — reads `text`.
  */
private[marcel] final case class RenderedOperationError(error: OperationError, text: String)

private[marcel] object RenderedOperationError:
  // Only Tapir's jsonBody decodes this; clients read OperationRejectedResponse.
  given Codec[RenderedOperationError] = Codec.from(
    Decoder.instance(cursor =>
      for
        error <- cursor.as[OperationError]
        text <- cursor.getOrElse[String]("text")(Messages.source(OperationError.message(error)))
      yield RenderedOperationError(error, text)
    ),
    Encoder.AsObject.instance(rendered =>
      rendered.error.asJsonObject.add("text", rendered.text.asJson)
    )
  )

  def of(error: OperationError, messages: Messages): RenderedOperationError =
    RenderedOperationError(error, messages(OperationError.message(error)))

/** The response body for refusals returned under the `errors` key. */
private[marcel] final case class OperationRejectedBody(errors: List[RenderedOperationError])
    derives Codec.AsObject

private[marcel] object OperationRejectedBody:
  /** The typed errors behind a refusal response, diagnostics included. Never serialized. */
  val errorsKey: Key[List[OperationError]] =
    Key.newKey[SyncIO, List[OperationError]].unsafeRunSync()

  def of(errors: List[OperationError], messages: Messages): OperationRejectedBody =
    OperationRejectedBody(errors.map(RenderedOperationError.of(_, messages)))

/** An [[OperationRejectedBody]] for a page built with other arguments than the command has now. */
private[marcel] final case class OutdatedPageRejectedBody(
    errors: List[RenderedOperationError],
    isOutdatedPage: true = true
) derives Codec.AsObject
