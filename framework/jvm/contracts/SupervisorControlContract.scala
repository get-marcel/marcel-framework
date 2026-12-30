package marcel.contracts

import java.time.Instant

import marcel.codec.*
import marcel.runtime.*
import marcel.contracts.AdminAccessContract.AdminAccessError
import marcel.contracts.AppServedContract.RequestActor
import marcel.contracts.{MarcelCodecSchemas, WireNames}
import marcel.contracts.ProductSchemas.{field, nullableField, product}
import sttp.model.StatusCode
import sttp.tapir.*
import sttp.tapir.Schema.annotations.description
import sttp.tapir.json.circe.*
import sttp.tapir.server.http4s.*

final case class NextWakeResponse(nextWakeAt: Option[Instant], activeAttempts: Int)
    derives MarcelCodec

object NextWakeResponse:
  given Schema[NextWakeResponse] =
    product[NextWakeResponse](
      "marcel.NextWakeResponse",
      nullableField(
        "nextWakeAt",
        MarcelCodecSchemas.epochMillisInstantSchema.description(
          "The earliest pending job deadline in epoch milliseconds; null when none is pending."
        ),
        _.nextWakeAt
      ),
      field("activeAttempts", Schema.schemaForInt, _.activeAttempts)
    )

final case class NextJobResponse(secondsUntilNextJob: Option[Long]) derives MarcelCodec

object NextJobResponse:
  given Schema[NextJobResponse] =
    product[NextJobResponse](
      "marcel.NextJobResponse",
      nullableField(
        "secondsUntilNextJob",
        Schema.schemaForLong.description(
          "Whole seconds until the next job is due; 0 while one runs or is overdue; null when " +
            "none is pending."
        ),
        _.secondsUntilNextJob
      )
    )

enum PromotionStatus:
  case AwaitingPromotion, Promoted, Quiesced, QuiescedBeforePromotion

object PromotionStatus extends WireNames[PromotionStatus]:
  protected def wireValues: List[PromotionStatus] = values.toList
  def wireName(status: PromotionStatus): String = status match
    case AwaitingPromotion => "awaitingPromotion"
    case Promoted => "promoted"
    case Quiesced => "quiesced"
    case QuiescedBeforePromotion => "quiescedBeforePromotion"

@description(
  "Whether the app is its writer: it admits writes and runs jobs only once promoted. " +
    "A quiesced app was promoted and refuses writes until it is un-quiesced; an app quiesced " +
    "before promotion never admits writes."
)
final case class PromotionResponse(status: PromotionStatus) derives MarcelCodec, Schema

final case class HandoffStatus(isWriter: Boolean, hasProxyRequests: Boolean)
    derives MarcelCodec,
      Schema

enum PromotionFailureCode:
  case QuiescedBeforePromotion, Quiesced, NotWritten, OutcomeUnknown, WriterFailed

object PromotionFailureCode extends WireNames[PromotionFailureCode]:
  protected def wireValues: List[PromotionFailureCode] = values.toList
  def wireName(code: PromotionFailureCode): String = code match
    case QuiescedBeforePromotion => "QUIESCED_BEFORE_PROMOTION"
    case Quiesced => "QUIESCED"
    case NotWritten => "NOT_WRITTEN"
    case OutcomeUnknown => "OUTCOME_UNKNOWN"
    case WriterFailed => "WRITER_FAILED"

@description(
  "Promotion did not complete and the app refuses writes. After NOT_WRITTEN the canonical log " +
    "does not hold the app's boot state; after QUIESCED_BEFORE_PROMOTION it does not either, " +
    "unless an earlier promote answered OUTCOME_UNKNOWN. After QUIESCED or WRITER_FAILED it " +
    "does, and a WRITER_FAILED app stops. After OUTCOME_UNKNOWN it may, and promoting again " +
    "settles it. The app logs the cause."
)
final case class PromotionFailedResponse(error: PromotionFailureCode) derives MarcelCodec, Schema

object PromotionFailedResponse:
  val Status: StatusCode = StatusCode.ServiceUnavailable

  def of(failure: PromotionFailure): PromotionFailedResponse =
    PromotionFailedResponse(failure match
      case PromotionFailure.QuiescedBeforePromotion => PromotionFailureCode.QuiescedBeforePromotion
      case PromotionFailure.Quiesced => PromotionFailureCode.Quiesced
      case _: PromotionFailure.NotWritten => PromotionFailureCode.NotWritten
      case _: PromotionFailure.OutcomeUnknown => PromotionFailureCode.OutcomeUnknown
      case _: PromotionFailure.WriterFailed => PromotionFailureCode.WriterFailed)

// All but nextJob need marcel:admin or the supervisor's token.
object SupervisorControlContract:

  private val adminEndpoint
      : Endpoint[Unit, RequestActor, AdminAccessError, Unit, Context[RequestActor]] =
    endpoint
      .contextIn[RequestActor]()
      .errorOut(AdminAccessContract.errorOutput)

  val nextWake =
    adminEndpoint.get
      .in(stringToPath("__marcel") / "admin" / "next-wake")
      .out(jsonBody[NextWakeResponse])
      .name("nextWake")
      .description("When pending jobs next need the app awake, and how many attempts run now.")

  val nextJob: PublicEndpoint[Unit, Unit, NextJobResponse, Any] =
    endpoint.get
      .in(stringToPath("__marcel") / "next-job")
      .out(header("Cache-Control", "no-store"))
      .out(jsonBody[NextJobResponse])
      .name("nextJob")
      .description(
        "How long until the next job, for anyone. While a job runs or is almost due, the app " +
          "holds the answer for up to 20 seconds."
      )

  val resetJobDrainAfterWake =
    adminEndpoint.post
      .in(stringToPath("__marcel") / "admin" / "jobs" / "wake-reset")
      .out(statusCode(StatusCode.NoContent).description("The job-drain hold is cleared."))
      .name("resetJobDrainAfterWake")
      .description("Clear the job-drain hold a snapshot-restored app carries.")

  val resetPresenceAfterWake =
    adminEndpoint.post
      .in(stringToPath("__marcel") / "admin" / "presence" / "wake-reset")
      .out(statusCode(StatusCode.NoContent).description("Presence counts are zeroed."))
      .name("resetPresenceAfterWake")
      .description("Zero the presence counts a snapshot-restored app carries.")

  val promotionStatus =
    adminEndpoint.get
      .in(stringToPath("__marcel") / "admin" / "promotion")
      .out(jsonBody[PromotionResponse])
      .name("promotionStatus")
      .description("Whether the app is its writer yet.")

  type PromoteError = AdminAccessError | PromotionFailedResponse

  val promote =
    endpoint.post
      .in(stringToPath("__marcel") / "admin" / "promote")
      .contextIn[RequestActor]()
      .errorOut(
        oneOf[PromoteError](
          AdminAccessContract.requiresLoginVariant,
          AdminAccessContract.missingScopeVariant,
          oneOfVariant(
            PromotionFailedResponse.Status,
            jsonBody[PromotionFailedResponse].description("The app did not become the writer.")
          )
        )
      )
      .out(jsonBody[PromotionResponse])
      .name("promote")
      .description(
        "Make the app its writer: write its boot state to the canonical log, then admit writes " +
          "and start jobs. Repeating it after success writes nothing."
      )

  // Machines of two releases can call each other here; supervisors never do.
  private val handoffEndpoint: Endpoint[String, Unit, Unit, Unit, Any] =
    endpoint
      .securityIn(auth.bearer[String]())
      .in(stringToPath("__marcel") / "admin" / "handoff")
      // `marcel deploy` relies on this 401, and on 404 without the handoff.
      .errorOut(statusCode(StatusCode.Unauthorized))

  val handoffStatus: Endpoint[String, Unit, Unit, HandoffStatus, Any] =
    handoffEndpoint.get
      .out(jsonBody[HandoffStatus])
      .name("handoffStatus")
      .description("How far this machine has taken the app over.")

  val handoff: Endpoint[String, Unit, Unit, Unit, Any] =
    handoffEndpoint.post
      .out(statusCode(StatusCode.Accepted))
      .name("handoff")
      .description("Hand the app over to the machine that takes its lease next.")

  val endpoints: List[AnyEndpoint] =
    List(
      nextWake,
      nextJob,
      resetJobDrainAfterWake,
      resetPresenceAfterWake,
      promotionStatus,
      promote
    )
