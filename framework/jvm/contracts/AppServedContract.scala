package marcel.contracts

import cats.data.Kleisli
import cats.effect.IO
import io.circe.{Decoder, Encoder}
import io.circe.parser.parse
import io.circe.syntax.*
import marcel.codec.MarcelCodec
import marcel.core.RefTo
import marcel.entity.User
import marcel.auth.{AuthMiddleware, BootstrapContract}
import org.http4s.{ContextRequest, HttpRoutes}
import sttp.model.StatusCode
import sttp.tapir.*
import sttp.tapir.Schema.annotations.description
import sttp.tapir.json.circe.*
import sttp.tapir.server.ServerEndpoint
import sttp.tapir.server.http4s.{Context, Http4sServerInterpreter, Http4sServerOptions}
import sttp.tapir.server.interceptor.decodefailure.DefaultDecodeFailureHandler
import sttp.tapir.server.model.ValuedEndpointOutput

import scala.util.control.NoStackTrace

enum InvalidRequestBodyCode:
  case InvalidRequestBody

object InvalidRequestBodyCode extends WireNames[InvalidRequestBodyCode]:
  protected def wireValues: List[InvalidRequestBodyCode] = values.toList
  def wireName(code: InvalidRequestBodyCode): String = code match
    case InvalidRequestBody => "INVALID_REQUEST_BODY"

@description("The app could not read the request body; the message names the problem.")
final case class InvalidRequestBodyResponse(error: InvalidRequestBodyCode, message: String)
    derives MarcelCodec,
      Schema

object InvalidRequestBodyResponse:
  val Status: StatusCode = StatusCode.BadRequest

  def apply(failureMessage: String): InvalidRequestBodyResponse =
    InvalidRequestBodyResponse(InvalidRequestBodyCode.InvalidRequestBody, failureMessage)

  private val body: EndpointIO.Body[String, InvalidRequestBodyResponse] =
    jsonBody[InvalidRequestBodyResponse].description("The request body is not readable.")

  val variant: EndpointOutput.OneOfVariant[InvalidRequestBodyResponse] =
    oneOfVariant(Status, body)

  val output: EndpointOutput[InvalidRequestBodyResponse] = statusCode(Status).and(body)

// A JSON body that fails with the messages of http4s's circe decoder.
object JsonRequestBody:

  final case class Unreadable(message: String) extends Exception(message), NoStackTrace

  def apply[T: Encoder: Decoder: Schema]: EndpointIO.Body[String, T] =
    customCodecJsonBody[T](using
      Codec.json[T](rawBody =>
        decode[T](rawBody).fold(
          message => DecodeResult.Error(rawBody, Unreadable(message)),
          DecodeResult.Value(_)
        )
      )(_.asJson.noSpaces)
    )

  def decode[T: Decoder](rawBody: String): Either[String, T] =
    if rawBody.isEmpty then Left("Malformed message body: Invalid JSON: empty body")
    else
      parse(rawBody) match
        case Left(_) => Left("Malformed message body: Invalid JSON")
        case Right(json) =>
          json.as[T].left.map(_ => s"Invalid message body: Could not decode JSON: $json")

// The endpoints the platform calls on a framework app.
object AppServedContract:

  val Title: String = "Marcel framework app-served API"

  val documentedEndpoints: List[AnyEndpoint] =
    BootstrapContract.endpoints ++ SchemaContract.endpoints ++ SupervisorControlContract.endpoints ++
      AccessOverviewContract.endpoints

  // The http4s context an endpoint reads: the actor AuthMiddleware verified.
  final case class RequestActor(actor: Option[RefTo[User]])

  private val decodeFailureHandler: DefaultDecodeFailureHandler[IO] =
    DefaultDecodeFailureHandler[IO]
      .response(failureMessage =>
        ValuedEndpointOutput(
          jsonBody[InvalidRequestBodyResponse],
          InvalidRequestBodyResponse(failureMessage)
        )
      )
      .copy(
        respond =
          DefaultDecodeFailureHandler.respond(_).map(_ => (InvalidRequestBodyResponse.Status, Nil)),
        failureMessage = context =>
          context.failure match
            case DecodeResult.Error(_, JsonRequestBody.Unreadable(message)) => message
            case _ => DefaultDecodeFailureHandler.FailureMessages.failureMessage(context)
      )

  // Unmatched requests fall through; exceptions propagate as on the DSL routes.
  private val interpreter = Http4sServerInterpreter[IO](
    Http4sServerOptions
      .customiseInterceptors[IO]
      .rejectHandler(None)
      .notAcceptableInterceptor(None)
      .exceptionHandler(None)
      .decodeFailureHandler(decodeFailureHandler)
      .options
  )

  def routes(endpoints: List[ServerEndpoint[Any, IO]]): HttpRoutes[IO] =
    interpreter.toRoutes(endpoints)

  /** The 400 of an endpoint with an input the server can fail to decode. */
  def decodeFailureOutput(input: EndpointInput[?]): Option[EndpointOutput[?]] =
    Option.when(hasDecodableInput(input))(InvalidRequestBodyResponse.output)

  private def hasDecodableInput(input: EndpointInput[?]): Boolean =
    input match
      case _: EndpointInput.PathCapture[?] | _: EndpointInput.PathsCapture[?] |
          _: EndpointInput.Query[?] | _: EndpointInput.QueryParams[?] | _: EndpointInput.Cookie[?] |
          _: EndpointIO.Header[?] | _: EndpointIO.FixedHeader[?] | _: EndpointIO.Headers[?] |
          _: EndpointIO.Body[?, ?] | _: EndpointIO.OneOfBody[?, ?] |
          _: EndpointIO.StreamBodyWrapper[?, ?] =>
        true
      case EndpointInput.Pair(left, right, _, _) =>
        hasDecodableInput(left) || hasDecodableInput(right)
      case EndpointIO.Pair(left, right, _, _) => hasDecodableInput(left) || hasDecodableInput(right)
      case EndpointInput.MappedPair(pair, _) => hasDecodableInput(pair)
      case EndpointIO.MappedPair(pair, _) => hasDecodableInput(pair)
      case auth: EndpointInput.Auth[?, ?] => hasDecodableInput(auth.input)
      case _ => false

  def actorRoutes(endpoints: List[ServerEndpoint[Context[RequestActor], IO]]): HttpRoutes[IO] =
    val contextRoutes = interpreter.toContextRoutes[RequestActor](endpoints)
    Kleisli(request =>
      contextRoutes(
        ContextRequest(RequestActor(AuthMiddleware.session(request).actor), request)
      )
    )
