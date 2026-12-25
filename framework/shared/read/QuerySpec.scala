package marcel.read

import marcel.core.*
import marcel.entity.*
import marcel.policy.*

/** A query spec is the args type, the result type, and the pure authorization logic for a
  * **read-only server operation** ([[ServerQueryHandler]] adds the effecting `run`). A query reads
  * the server's full state and/or external systems and returns a typed result `R` — it never
  * appends events, never takes the writer lock. It serves a read through a port: a third-party API
  * or a secret the browser can't hold (Stripe lookup, search, FX rate, address autocomplete). A
  * read of app data alone that the browser holds only a slice of (top-N, counts, a privacy-gated
  * aggregate) is a [[LiveQuerySpec]], whose result stays current.
  *
  * Mirror of [[CommandSpec]] minus `validate`/`optimisticHint` (a read has no optimistic shadow and
  * no stateful precondition — reject from `run` if the read itself decides so) plus the result
  * codecs. Cross-compiles to JVM + Scala.js so the client dispatches typed and decodes `R` typed.
  *
  *   - `S` (contravariant) — the app schema; `prove`/`run` see a `TypedDb[S]`.
  *   - `AuthContext` (contravariant) — the precomputed auth facts the access rule consumes.
  *   - `A` — the args.
  *   - `P` (covariant) — the authorization proof the access rule produces (`User`/`Unit`/...), same
  *     vocabulary as commands.
  *   - `R` — the result type. Needs `derives MarcelCodec` on the app side.
  *
  * The wire name defaults to the spec's class/object name (`object SearchProductsQuery` →
  * `QueryName("SearchProductsQuery")`); override `name` only when the class name diverges from the
  * desired wire name.
  */
trait QuerySpec[-S, -AuthContext, A, +P, R](using
    val argsEncoder: io.circe.Encoder[A],
    val argsDecoder: io.circe.Decoder[A],
    val resultEncoder: io.circe.Encoder[R],
    val resultDecoder: io.circe.Decoder[R]
):
  def name: QueryName = QueryName(SpecName.of(this))

  def access: AccessRule[S, AuthContext, A, P]

  /** Prove authorization and return the typed proof on success. Handed to
    * [[ServerQueryHandler.run]] so a `run` body names a `User` instead of `Option[User]`.
    */
  final def prove(
      args: A,
      actor: Option[User],
      db: TypedDb[S],
      authContext: AuthContext
  ): Either[List[OperationError], P] =
    access.prove(args, AccessCtx(actor, db, authContext))

  /** Server-enforced authorization, derived from the access rule. Same rule the client UI evaluates
    * for show/hide; the server still runs it before `run`.
    */
  final def authorize(
      args: A,
      actor: Option[User],
      db: TypedDb[S],
      authContext: AuthContext
  ): List[OperationError] =
    prove(args, actor, db, authContext).fold(identity, _ => Nil)

  /** Client/UI convenience for hiding or disabling controls before dispatching the query. */
  final def canRun(
      args: A,
      actor: Option[User],
      db: TypedDb[S],
      authContext: AuthContext
  ): Boolean =
    prove(args, actor, db, authContext).isRight

/** Raised when `POST /__marcel/queries/<name>` names a query the app didn't register. Mirrors
  * [[UnknownCommandError]]; the route maps it to 404.
  */
final case class UnknownQueryError(query: QueryName)
    extends MarcelError(FrameworkErrors.UnknownQuery, s"unknown query: ${query.value}")

/** The wire name of a spec object: its class name without the object suffix. */
private[marcel] object SpecName:
  def of(spec: AnyRef): String =
    val raw = spec.getClass.getSimpleName
    if raw.endsWith("$") then raw.dropRight(1) else raw
