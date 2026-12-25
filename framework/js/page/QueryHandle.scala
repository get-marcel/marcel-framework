package marcel.page

import io.circe.Decoder
import marcel.core.*
import marcel.entity.*
import marcel.read.*
import marcel.i18n.{t, FrameworkCopy, Message}

/** Dispatch handle for a read-only [[QuerySpec]] — the read-side twin of [[ActionHandle]]. Declare
  * one per query in the page model, run it on an event, and read `isLoading` / `resultFor` /
  * `lastError` from the handle in the view. The shell routes the typed response back into the
  * handle (decoding `R` via the spec's decoder) — pages wire nothing, exactly like commands.
  *
  * {{{
  * case class Model(
  *     term: String = "",
  *     search: QueryHandle[Schema, AuthContext, SearchProductsQuery, List[ProductHit]] =
  *       SearchProductsQuery.query
  * )
  *
  * // update
  * case Msg.SearchClicked =>
  *   val (h, out) = m.search.run(SearchProductsQuery(m.term), viewer.actor, db, authContext)
  *   (m.copy(search = h), out)
  *
  * // view
  * val currentArgs = SearchProductsQuery(m.term)
  * if m.search.isLoading then text("Searching…")
  * else m.search.resultFor(currentArgs) match
  *   case Some(hits) => ul(hits.map(h => li(text(h.name))))
  *   case None       => text("")
  * }}}
  *
  * Unlike `ActionHandle`, a re-`run` while one is in flight is NOT debounced: it supersedes the
  * previous request (last-wins), so "search as you type" works. The superseded response arrives
  * with a stale `reqId` and is dropped (`resolve`/`reject`/`fail` only apply when `reqId ==
  * lastReqId`).
  */
final class QueryHandle[S, AuthContext, A, R] private (
    private val spec: QuerySpec[S, AuthContext, A, Any, R],
    private val activeQueryRequest: Option[QueryHandle.ActiveQueryRequest[A]],
    private val resolvedQueryResult: Option[QueryHandle.ResolvedQueryResult[A, R]],
    val lastError: Option[String]
):
  /** True while the latest dispatched request still owns this handle. */
  def isLoading: Boolean = activeQueryRequest.nonEmpty

  /** Latest dispatched request id, used by the framework shell for last-wins delivery. */
  private[marcel] def lastReqId: Option[ClientReqId] =
    activeQueryRequest.map(_.clientReqId)

  /** Arguments belonging to the currently resolved value, when one exists. */
  def resolvedArgs: Option[A] = resolvedQueryResult.map(_.args)

  private def transition(
      nextActiveQueryRequest: Option[QueryHandle.ActiveQueryRequest[A]],
      nextResolvedQueryResult: Option[QueryHandle.ResolvedQueryResult[A, R]],
      nextLastError: Option[String]
  ): QueryHandle[S, AuthContext, A, R] =
    new QueryHandle(spec, nextActiveQueryRequest, nextResolvedQueryResult, nextLastError)

  /** Validate-authorize locally + dispatch. Local authorization failures land on `lastError`
    * immediately (no request sent); otherwise sets `isLoading` and emits `PageEffect.Query`. Always
    * dispatches (no debounce) — see the class doc on last-wins.
    */
  def run(
      args: A,
      actor: Option[User],
      db: TypedDb[S],
      authContext: AuthContext
  ): (QueryHandle[S, AuthContext, A, R], PageEffect[Nothing, S, AuthContext]) =
    spec.authorize(args, actor, db, authContext).headOption match
      case Some(err) =>
        // Clear the request and its arguments together: a locally-rejected rerun must invalidate
        // any still-in-flight request, else its older response could overwrite this rejection.
        (
          transition(
            nextActiveQueryRequest = None,
            nextResolvedQueryResult = resolvedQueryResult,
            nextLastError = Some(t(OperationError.message(err)))
          ),
          PageEffect.None
        )
      case None =>
        val reqId = ClientReqId.fresh()
        (
          transition(
            nextActiveQueryRequest = Some(QueryHandle.ActiveQueryRequest(reqId, args)),
            nextResolvedQueryResult = resolvedQueryResult,
            nextLastError = None
          ),
          PageEffect.Query(spec, args, reqId)
        )

  /** The resolved value only when it belongs to `currentArgs`. A page should derive one argument
    * value from its current model, pass it to `run`, and use that same derivation in the view.
    */
  def resultFor(currentArgs: A): Option[R] =
    resolvedQueryResult.collect {
      case queryResult if queryResult.args == currentArgs => queryResult.result
    }

  private[marcel] def resultDecoder: Decoder[R] = spec.resultDecoder

  private[marcel] def resolve(
      clientReqId: ClientReqId,
      result: R
  ): QueryHandle[S, AuthContext, A, R] =
    activeQueryRequest match
      case Some(queryRequest) if queryRequest.clientReqId == clientReqId =>
        transition(
          nextActiveQueryRequest = None,
          nextResolvedQueryResult =
            Some(QueryHandle.ResolvedQueryResult(queryRequest.args, result)),
          nextLastError = None
        )
      case _ => this

  /** Framework-applied (shell) on server rejection. */
  private[marcel] def reject(
      clientReqId: ClientReqId,
      errors: List[OperationError]
  ): QueryHandle[S, AuthContext, A, R] =
    if !lastReqId.contains(clientReqId) then this
    else
      transition(
        nextActiveQueryRequest = None,
        nextResolvedQueryResult = resolvedQueryResult,
        nextLastError = errors.headOption
          .map(error => t(OperationError.message(error)))
          .orElse(Some(t(FrameworkCopy.queryRejected)))
      )

  /** Framework-applied (shell) on transport failure. */
  private[marcel] def fail(
      clientReqId: ClientReqId,
      message: Message
  ): QueryHandle[S, AuthContext, A, R] =
    if !lastReqId.contains(clientReqId) then this
    // Rendered HERE: `lastError` is a String because the view reads it as one.
    else
      transition(
        nextActiveQueryRequest = None,
        nextResolvedQueryResult = resolvedQueryResult,
        nextLastError = Some(t(message))
      )

  def clear: QueryHandle[S, AuthContext, A, R] =
    transition(
      nextActiveQueryRequest = activeQueryRequest,
      nextResolvedQueryResult = None,
      nextLastError = None
    )

  /** Invalidate state that predates a server-confirmed write. The proof parameter deliberately
    * makes invalidation unavailable for optimistic or merely attempted commands. Any request
    * already in flight is superseded too, so its potentially pre-write response cannot restore
    * stale data after the confirmation.
    */
  def expireOn(
      @scala.annotation.unused confirmedCommand: ConfirmedCommand
  ): QueryHandle[S, AuthContext, A, R] =
    transition(
      nextActiveQueryRequest = None,
      nextResolvedQueryResult = None,
      nextLastError = lastError
    )

object QueryHandle:
  private final case class ActiveQueryRequest[A](clientReqId: ClientReqId, args: A)
  private final case class ResolvedQueryResult[A, R](args: A, result: R)

  private[marcel] def fresh[S, AuthContext, A, R](
      spec: QuerySpec[S, AuthContext, A, Any, R]
  ): QueryHandle[S, AuthContext, A, R] =
    new QueryHandle(spec, None, None, None)

extension [S, AuthContext, A, P, R](spec: QuerySpec[S, AuthContext, A, P, R])
  def query: QueryHandle[S, AuthContext, A, R] =
    QueryHandle.fresh(spec.asInstanceOf[QuerySpec[S, AuthContext, A, Any, R]])
