package marcel.simulator

import java.time.Instant

import cats.effect.IO
import cats.syntax.bifunctor.*
import cats.syntax.foldable.*
import io.circe.Json
import io.circe.syntax.*
import marcel.auth.JwtCodec
import marcel.transport.{DbSyncResponse, OperationRejectedResponse, QueryRequest, QueryResponse}
import marcel.core.{EntityInstance, EntityName, OperationError, QueryName, RawDb, Ref, RefTo}
import marcel.entity.User
import marcel.read.{LiveQueryKey, LiveQueryOutcome}
import marcel.runtime.WallClock
import marcel.server.OperationRejectedBody
import marcel.sync.{SyncBootstrap, SyncBootstrapRequest}
import org.http4s.circe.CirceEntityCodec.{circeEntityDecoder, circeEntityEncoder}
import org.http4s.headers.Authorization
import org.http4s.{AuthScheme, Credentials, HttpApp, Method, Request, Response, Status, Uri}

import scala.concurrent.duration.{DurationInt, FiniteDuration}

/** The scenario's HTTP client onto the app under test: an ordinary request through the app's OWN
  * `MarcelServer.routes`, run in process (no socket) with one viewer's bearer token, so the real
  * `AuthMiddleware`, route body and `ReadRules.visible` decide every row that comes back — not a
  * simulator re-implementation, and not a direct `ReadPolicy.visibleDb` call either. Contrast with
  * the omniscient [[World]], which reads the raw projection with no policy applied.
  *
  * Covers the snapshot and per-entity read routes only. The `?since=` catch-up path and WS slice
  * subscriptions carry visibility-relevant logic of their own that no `viewedBy` assertion
  * exercises.
  */
private[simulator] final class ScenarioWire(
    httpApp: HttpApp[IO],
    unboundedEntityNames: List[EntityName]
):

  /** Every row the app serves this viewer, per entity; `None` is the anonymous viewer (no token).
    * The snapshot route deliberately strips `@unbounded` entities (a real client hydrates those
    * over WS slices), so they are re-read through the per-entity route and merged back — a
    * visibility assertion with a silent hole is worse than none.
    */
  def visibleRows(viewer: Option[RefTo[User]]): IO[RawDb] =
    for
      snapshot <- snapshotRows(viewer)
      complete <- unboundedEntityNames.foldLeftM(snapshot)((rows, entityName) =>
        entityRows(viewer, entityName)
          .map(ScenarioWire.withEntityRows(rows, entityName, _))
      )
    yield complete

  /** Runs a server query as this viewer through `POST /__marcel/queries/<name>`. */
  def askQuery(
      viewer: Option[RefTo[User]],
      queryName: QueryName,
      args: Json,
      resultBinding: Option[ResultBinding]
  ): IO[QueryWireOutcome] =
    val uri = ScenarioWire.queryUri(queryName)
    httpApp.run(ScenarioWire.queryRequest(uri, viewer, args)).flatMap { response =>
      response
        .as[Json]
        .flatMap(body =>
          ScenarioWire
            .queryOutcomeIn(response.status, body, resultBinding)
            .fold(
              decodeError =>
                IO.raiseError(
                  ScenarioObservationFailure(
                    s"the query call to $uri answered ${decodeError.render}"
                  )
                ),
              outcome => IO.pure(ScenarioWire.withDiagnostics(outcome, response))
            )
        )
    }

  /** The current outcome of one live query for this viewer, read off the positioned snapshot. */
  def watchLiveQuery(viewer: Option[RefTo[User]], key: LiveQueryKey): IO[LiveQueryOutcome] =
    read(
      ScenarioWire.watchRequest(ScenarioWire.positionedSnapshotUri, viewer, key),
      ScenarioWire.liveQueryOutcomeIn(_, key)
    )

  private def snapshotRows(viewer: Option[RefTo[User]]): IO[RawDb] =
    read(ScenarioWire.request(ScenarioWire.snapshotUri, viewer), ScenarioWire.snapshotRowsIn)

  private def entityRows(
      viewer: Option[RefTo[User]],
      entityName: EntityName
  ): IO[Map[Ref, EntityInstance]] =
    read(
      ScenarioWire.request(ScenarioWire.entityUri(entityName), viewer),
      ScenarioWire.entityRowsIn
    )

  /** Any non-200, or a body the framework's own route shapes say cannot happen, is a simulator bug
    * rather than an assertion outcome — raised so the step handler reports it against the step.
    */
  private def read[A](
      request: Request[IO],
      rowsIn: Json => Either[ScenarioWireDecodeError, A]
  ): IO[A] =
    val uri = request.uri
    httpApp.run(request).flatMap { response =>
      if response.status != Status.Ok then
        IO.raiseError(
          ScenarioObservationFailure(ScenarioWire.unexpectedStatus(uri, response.status))
        )
      else
        response
          .as[Json]
          .flatMap(body =>
            rowsIn(body).fold(
              decodeError =>
                IO.raiseError(
                  ScenarioObservationFailure(
                    s"the wire read of $uri answered ${decodeError.render}"
                  )
                ),
              IO.pure
            )
          )
    }

/** How a query call settled, as the wire reports it. Three outcomes rather than an `Either`: a
  * refusal is something a step may be asserting, and an unregistered query is neither.
  */
enum QueryWireOutcome:
  case Answered(result: Json, binding: Either[String, Option[Any]])
  case Refused(errors: List[OperationError])
  case QueryNotRegistered

/** A response body the framework's own route shapes say cannot happen — a simulator bug, never an
  * assertion outcome. Rendered into [[ScenarioObservationFailure]] at the read site.
  */
enum ScenarioWireDecodeError:
  case SnapshotEnvelopeUnreadable(decodeFailure: String)
  case EntityBodyUnreadable(decodeFailure: String)
  case QueryEnvelopeUnreadable(decodeFailure: String)
  case QueryRejectionUnreadable(decodeFailure: String)
  case PositionedSnapshotUnreadable(decodeFailure: String)
  case WatchedKeyUnanswered(queryName: QueryName)

  /** A status the simulator has no outcome for. The route does answer 500, so the body is carried:
    * the number alone gives the author nothing to act on.
    */
  case UnexpectedQueryStatus(statusCode: Int, body: String)

  def render: String = this match
    case SnapshotEnvelopeUnreadable(decodeFailure) =>
      s"a body with no readable `db` field: $decodeFailure"
    case EntityBodyUnreadable(decodeFailure) =>
      s"a body that is not a row map: $decodeFailure"
    case QueryEnvelopeUnreadable(decodeFailure) =>
      s"a 200 with no readable `result` field: $decodeFailure"
    case QueryRejectionUnreadable(decodeFailure) =>
      s"a refusal with no readable `errors` list: $decodeFailure"
    case PositionedSnapshotUnreadable(decodeFailure) =>
      s"a body that is not a full positioned snapshot: $decodeFailure"
    case WatchedKeyUnanswered(queryName) =>
      s"a snapshot with no outcome for the watched live query '${queryName.value}'"
    case UnexpectedQueryStatus(statusCode, body) =>
      s"$statusCode, which the simulator has no query outcome for: $body"

object ScenarioWire:

  /** The signing key for every scenario session token. Fixed, not random: a scenario run is
    * deterministic by principle and the token never leaves this process. A `def`, not a `val`,
    * because a shared `Array` is mutable — every caller gets its own copy.
    */
  def sessionSecret: Array[Byte] =
    "marcel-simulator-session-secret-0123456789abcdef".getBytes("UTF-8")

  val sessionTokenTtl: FiniteDuration = 1.hour

  val snapshotUri: Uri = Uri.unsafeFromString("/__marcel/db")

  def entityUri(entityName: EntityName): Uri =
    Uri.unsafeFromString(s"/__marcel/db/${Uri.encode(entityName.value)}")

  /** Stamped from HOST wall time, deliberately without an `iat`: `JwtCodec.verify` checks time
    * claims against the JVM's own clock, not the scenario's [[marcel.effects.MovableClock]], so a
    * scenario set in 1999 or 2099 would otherwise mint a token its own verifier reads as expired —
    * and `AuthMiddleware` answers an unverifiable token by silently resolving to the ANONYMOUS
    * actor, the worst failure mode for a visibility assertion.
    */
  def sessionToken(viewer: RefTo[User], now: Instant): String =
    JwtCodec.sign(
      sessionSecret,
      viewer,
      now = now,
      ttl = sessionTokenTtl,
      withIssuedAt = false
    )

  /** Bearer, not the `marcel-jwt` cookie: the framework's documented non-browser transport, so a
    * scenario's request has the shape of the transport it models. Not an origin-policy claim:
    * `OriginGuard` is applied in `MarcelServer.run`, outside the stack a scenario runs, so nothing
    * origin-related executes on a scenario read or on the query POST.
    */
  def request(uri: Uri, viewer: Option[RefTo[User]]): Request[IO] =
    authenticated(Request[IO](Method.GET, uri), viewer)

  def queryUri(queryName: QueryName): Uri =
    Uri.unsafeFromString(s"/__marcel/queries/${Uri.encode(queryName.value)}")

  def queryBody(args: Json): Json = QueryRequest(args).asJson

  def queryRequest(uri: Uri, viewer: Option[RefTo[User]], args: Json): Request[IO] =
    authenticated(Request[IO](Method.POST, uri).withEntity(queryBody(args)), viewer)

  val positionedSnapshotUri: Uri = Uri.unsafeFromString("/__marcel/db?sync=2")

  /** The recovery request of a client that holds nothing and watches `key` alone. */
  def watchRequest(uri: Uri, viewer: Option[RefTo[User]], key: LiveQueryKey): Request[IO] =
    authenticated(
      Request[IO](Method.POST, uri)
        .withEntity(SyncBootstrapRequest(Set.empty, None, Set(key)).asJson),
      viewer
    )

  /** The outcome a positioned snapshot body carries for `key`. */
  def liveQueryOutcomeIn(
      body: Json,
      key: LiveQueryKey
  ): Either[ScenarioWireDecodeError, LiveQueryOutcome] =
    body
      .as[SyncBootstrap[Json]]
      .left
      .map(failure => ScenarioWireDecodeError.PositionedSnapshotUnreadable(failure.message))
      .flatMap {
        case SyncBootstrap.FullSnapshot(snapshot) =>
          snapshot.liveResults.outcomes
            .get(key)
            .toRight(ScenarioWireDecodeError.WatchedKeyUnanswered(key.name))
        case _: SyncBootstrap.ReuseCache[?] =>
          Left(
            ScenarioWireDecodeError.PositionedSnapshotUnreadable("the body reused a cache")
          )
      }

  private def authenticated(request: Request[IO], viewer: Option[RefTo[User]]): Request[IO] =
    viewer.fold(request)(userRef =>
      request.putHeaders(
        Authorization(
          Credentials.Token(
            AuthScheme.Bearer,
            sessionToken(userRef, WallClock.unsafeNow())
          )
        )
      )
    )

  /** Enough of an unexpected body to name the failure, short of a response dump in a step report.
    */
  val unexpectedBodyBudget: Int = 500

  def truncatedBody(body: Json): String =
    val rendered = body.noSpaces
    if rendered.length <= unexpectedBodyBudget then rendered
    else s"${rendered.take(unexpectedBodyBudget)}… (${rendered.length} chars)"

  /** The query route's four answers, and nothing else: 200 carries `{"result": ...}`, 401/403/422
    * the shared `OperationRejectedBody`, 404 an unregistered query. Any other status, and an empty
    * `errors` list, come back as a decode error raised against the step — a framework-level failure
    * rather than an assertion outcome, and an empty list would silently satisfy `Rejected`.
    */
  def queryOutcomeIn(
      status: Status,
      body: Json,
      resultBinding: Option[ResultBinding]
  ): Either[ScenarioWireDecodeError, QueryWireOutcome] =
    status match
      case Status.Ok =>
        body
          .as[QueryResponse[Json]]
          .bimap(
            failure => ScenarioWireDecodeError.QueryEnvelopeUnreadable(failure.message),
            response =>
              QueryWireOutcome.Answered(
                response.result,
                resultBinding.fold[Either[String, Option[Any]]](Right(None))(binding =>
                  binding.decode(response.result).map(Some(_))
                )
              )
          )
      case Status.NotFound => Right(QueryWireOutcome.QueryNotRegistered)
      case Status.Unauthorized | Status.Forbidden | Status.UnprocessableContent =>
        body
          .as[OperationRejectedResponse]
          .left
          .map(failure => ScenarioWireDecodeError.QueryRejectionUnreadable(failure.message))
          .map(_.errors)
          .flatMap {
            case Nil =>
              Left(ScenarioWireDecodeError.QueryRejectionUnreadable("the `errors` list was empty"))
            case errors => Right(QueryWireOutcome.Refused(errors))
          }
      case other =>
        Left(ScenarioWireDecodeError.UnexpectedQueryStatus(other.code, truncatedBody(body)))

  // In-process scenarios report defect diagnostics the HTTP body omits.
  private def withDiagnostics(outcome: QueryWireOutcome, response: Response[IO]): QueryWireOutcome =
    outcome match
      case QueryWireOutcome.Refused(_) =>
        response.attributes
          .lookup(OperationRejectedBody.errorsKey)
          .fold(outcome)(QueryWireOutcome.Refused(_))
      case other => other

  /** The rows of a `GET /__marcel/db` snapshot body. */
  def snapshotRowsIn(body: Json): Either[ScenarioWireDecodeError, RawDb] =
    body
      .as[DbSyncResponse]
      .left
      .map(failure => ScenarioWireDecodeError.SnapshotEnvelopeUnreadable(failure.message))
      .flatMap {
        case DbSyncResponse.Snapshot(db, _) => Right(db)
        case DbSyncResponse.Delta(_) =>
          Left(ScenarioWireDecodeError.SnapshotEnvelopeUnreadable("the body was a delta"))
      }

  /** The rows of a `GET /__marcel/db/<entity>` body, keyed by ref. */
  def entityRowsIn(body: Json): Either[ScenarioWireDecodeError, Map[Ref, EntityInstance]] =
    body
      .as[Map[Ref, EntityInstance]]
      .left
      .map(failure => ScenarioWireDecodeError.EntityBodyUnreadable(failure.message))

  /** Empty means the viewer sees no row of that entity, which `RawDb` spells as an ABSENT key — the
    * same shape `ReadPolicy.visibleDb` produces — never as a key holding an empty map.
    */
  def withEntityRows(
      rows: RawDb,
      entityName: EntityName,
      entityRows: Map[Ref, EntityInstance]
  ): RawDb =
    if entityRows.isEmpty then rows - entityName else rows.updated(entityName, entityRows)

  def unexpectedStatus(uri: Uri, status: Status): String =
    s"the wire read of $uri answered ${status.code}, not 200"
