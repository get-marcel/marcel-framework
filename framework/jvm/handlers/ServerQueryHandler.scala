package marcel.handlers

import marcel.core.*
import marcel.entity.*
import marcel.forms.*
import marcel.policy.*
import marcel.read.*
import marcel.server.*

import io.circe.Json

/** A [[QuerySpec]] plus the read-only effecting logic that turns args into a typed result `R`. The
  * JVM counterpart of [[CommandHandler]] for the read side — no events, no writer lock, no commit.
  * Parametrized like the command handler:
  *   - `S` (contravariant) — schema; `run` receives `using db: TypedDb[S]`.
  *   - `AuthContext` (contravariant) — consumed by the spec's `access` rule via `prove`.
  *   - `Ports` (contravariant) — the command-effects registry, passed as the explicit `effects`
  *     parameter. A query that touches no external effect binds `Ports = Any` and ignores it — by
  *     contravariance it slots into any `RuntimeOptions[..., CPorts, ...]`. A read of app data
  *     alone is a [[LiveQueryHandler]].
  *   - `A` / `P` / `R` — args, authorization proof, result.
  *
  * Apps go through the per-app `ServerQuery[A, P, R]` alias (in `jvm/Handlers.scala`) and the
  * `AuthedQuery[A, R]` / `PublicQuery[A, R]` spec aliases (in `shared/Entities.scala`).
  *
  * `run` is synchronous: call blocking HTTP/SDKs inline; the runtime wraps the call in
  * `IO.blocking` on the virtual-thread pool. A throw becomes an `OperationError` (`QUERY_THREW`)
  * and the response is a rejection. Unlike a command handler, nothing is ever persisted, so there
  * is no replay concern — a query is free to read non-deterministic external state.
  */
abstract class ServerQueryHandler[-S, -AuthContext, -Ports, A, P, R](
    val spec: QuerySpec[S, AuthContext, A, P, R]
)(using
    argsValidator: MarcelValidator[A]
) extends QuerySpec[S, AuthContext, A, P, R](using
      spec.argsEncoder,
      spec.argsDecoder,
      spec.resultEncoder,
      spec.resultDecoder
    ):

  /** Query bodies hold only `ReadEffect`: a query commits nothing, so no committed fact stands
    * behind a write.
    */
  protected given readEffectCapability: marcel.effects.ReadEffect =
    marcel.effects.ReadEffect.grant

  override def name: QueryName = spec.name
  def access: AccessRule[S, AuthContext, A, P] = spec.access

  /** App-author entry point. Read `db` (contextual) and/or call `effects` ports; return the typed
    * result or an `OperationError`. Synchronous — see the class doc.
    */
  def run(args: A, proof: P, ports: Ports)(using
      db: TypedDb[S]
  ): Either[OperationError, R]

  /** Framework-internal: prove → validate args → run, then encode the result. Mirrors
    * `CommandHandler.handleOnErrors`. Returns the result as `Json` so the runtime stays agnostic to
    * `R`.
    */
  final def runOnErrors(
      db: TypedDb[Any],
      args: A,
      actor: Option[User],
      ports: Ports,
      authContext: AuthContext
  ): Either[List[OperationError], Json] =
    given schemaDb: TypedDb[S] = db.as[S]
    argsValidator.validate(args) match
      case err :: rest => Left((err :: rest).map(_.toOperationError))
      case Nil =>
        prove(args, actor, schemaDb, authContext) match
          case Left(accessErrors) => Left(accessErrors)
          case Right(proof) =>
            run(args, proof, ports).left.map(List(_)).map(resultEncoder.apply)

  final def runFromJsonErrors(
      db: TypedDb[Any],
      argsJson: Json,
      actor: Option[User],
      ports: Ports,
      authContext: AuthContext
  ): Either[List[OperationError], Json] =
    argsDecoder.decodeJson(argsJson) match
      case Left(err) => Left(List(OperationErrors.fromDecodingFailure(err)))
      case Right(args) => runOnErrors(db, args, actor, ports, authContext)
