---
name: "server-query"
description: "Use when a page needs a read through a third-party API, a secret the browser can't hold or a port (Stripe lookup, product search, FX rate, address autocomplete, an LLM summary). Covers the ServerQuery primitive: a QuerySpec (args + access + result) plus a synchronous `run` that calls `ports`, may read `db`, and returns a typed result WITHOUT appending events, dispatched from a page via a QueryHandle. In the AppContract it is an `external-query` use case. The `live-query` skill's table places every other read; a write is a command or root Service."
---

# server-query — read-only server operations

A **ServerQuery** is the read-side twin of a command: it reads server state
and/or external effects and returns a typed result `R`, but it **never
appends events and never takes the writer lock**. Route: `POST
/__marcel/queries/<name>`. Because nothing is persisted, there is no replay concern —
a query may freely read non-deterministic external state.

## When (and when NOT)

Reach for a ServerQuery, declared in the AppContract as an `external-query`
use case, when a read needs an external service, a secret or a port: Stripe
charge/subscription status, product search, FX rate, address autocomplete, an
LLM "summarize these" call. It may read `db` along the way.

Do **NOT** use a ServerQuery for:

- App data alone that the reader does not fully hold → a live query
  (`live-query` skill). An existing ServerQuery of this kind is valid.
- A computation over data the reader fully holds, however much it computes (a
  stock balance over the movements an admin's slice holds) → write a plain pure
  function in `shared/repositories/<Root>Repository.scala` and call it from the
  page over its `db` (see the `db-aggregates` / `query-db` skills). It is no
  contract use case, needs no round-trip, and stays current after every
  command, while a ServerQuery result goes stale until it runs again.
- Anything that changes state → that's a command. And **never base a write on
  a query result**: if a read must fund an event, do the read *inside* the
  command handler and record what it saw in the event. A ServerQuery is for
  showing/deciding on the client only.

Persisting the read is the exception: if you genuinely want to store the
result (audit, deliberate cache), that's a command, not a query.

## The three pieces

### 1. Spec — `shared/Queries.scala`

<!-- compile-check -->
```scala
case class SearchProductsArgs(term: NonEmptyString) derives MarcelCodec
case class ProductHit(name: String, priceCents: MoneyCents["USD"]) derives MarcelCodec
case class SearchResult(hits: List[ProductHit]) derives MarcelCodec

object SearchProductsQuerySpec extends AuthedQuery[SearchProductsArgs, SearchResult]:
  def access = AccessRule.authenticated[Schema, SearchProductsArgs]
```

`AuthedQuery[A, R]` proves `User`; `PublicQuery[A, R]` proves `Unit` — same
proof vocabulary as `Authed`/`Public`. The result type needs `derives
MarcelCodec` (it round-trips to the browser).

### 2. Handler — `jvm/Handlers.scala` alias `ServerQuery[A, P, R]`

`run` is **synchronous** like `Handler.handle`: read `db` (contextual), call
sync effect ports via `ports`, return `Right(result)` or
`Left(OperationError)`. Blocking HTTP/SDK calls are fine (the runtime wraps
the call in `IO.blocking` on the virtual-thread pool). A throw becomes a
`QUERY_THREW` rejection. The failure sentence is a `Copy` definition
(`searchUnavailable` here, see the `i18n` skill).

<!-- compile-check -->
```scala
// jvm/Handlers.scala
object SearchProductsQuery extends ServerQuery(SearchProductsQuerySpec):
  def run(args: SearchProductsArgs, actor: User, ports: CommandPorts)(using
      db: Db
  ): Either[OperationError, SearchResult] =
    ports.catalog.search_!(args.term) match
      case Right(rows) => Right(SearchResult(rows.map(row => ProductHit(row.name, row.price))))
      case Left(_) => Left(OperationError.Form("SEARCH_UNAVAILABLE", Copy.searchUnavailable))
```

`ports` is the same `CommandPorts` a command handler sees — declare the port
the same way (see the `external-effect` skill).

Register it: `override def queries = List(SearchProductsQuery)`.

### 3. Page — drive it with a `QueryHandle`

A `QueryHandle` is to a query what an `ActionHandle` is to a command, plus an
argument-bound resolved value. Declare one in the model, `.run(...)` it on an
event, and read `isLoading` / `resultFor(currentArgs)` / `lastError` from the
handle. The shell does the POST and routes the typed result back — you wire
nothing. `resultFor` returns a value only when the current arguments equal
`resolvedArgs`, so a response for an old search/filter cannot render under new
controls. Derive the arguments from the model in one place and use it in
both `update` and `view`:

<!-- compile-check-js -->
```scala
// js/pages/CatalogSearchPage.scala
import scala.annotation.unused

object CatalogSearchPage:

  case class Model(
      term: String = "",
      search: QueryHandle[Schema, AuthContext, SearchProductsArgs, SearchResult] =
        SearchProductsQuerySpec.query
  )

  enum Msg:
    case SearchClicked

  private def searchArgs(model: Model): Option[SearchProductsArgs] =
    NonEmptyString.parse(model.term.trim).toOption.map(SearchProductsArgs(_))

  def update(
      model: Model,
      db: Db,
      viewer: Viewer,
      authContext: AuthContext,
      msg: Msg
  ): (Model, PageEffect[Msg, Schema, AuthContext]) = msg match
    case Msg.SearchClicked =>
      searchArgs(model) match
        case Some(args) =>
          val (search, effect) = model.search.run(args, viewer.actor, db, authContext)
          (model.copy(search = search), effect)
        case None => (model, PageEffect.None)

  def view(
      model: Model,
      @unused db: Db,
      @unused viewer: Viewer,
      @unused authContext: AuthContext
  ): Html[Msg] =
    val results = searchArgs(model).flatMap(model.search.resultFor) match
      case Some(result) => ul(result.hits.map(hit => li(text(hit.name))))
      case None => Html.empty
    div(
      if model.search.isLoading then SliceView.skeleton(3) else results,
      model.search.lastError.map(error => p(text(error))).getOrElse(Html.empty)
    )
```

A re-`run` while one is in flight supersedes the previous request
(last-wins) — "search as you type" works; the stale response is dropped.

When a confirmed sibling command makes a resolved lookup stale, expire it in
the app shell's `commandConfirmed` hook. The proof type makes expiry
confirmation-driven; dispatching a command is not enough:

<!-- compile-check-skip: an override, which compiles only inside the App object -->
```scala
override def commandConfirmed[M](
    page: Page[M],
    confirmed: ConfirmedCommand
): Option[(M, PageEffect[PageMsg, Schema, AuthContext])] =
  page match
    case Page.Catalog(pm) if confirmed.is(UpdateProductCommand) =>
      Some((pm.copy(search = pm.search.expireOn(confirmed)), PageEffect.None))
    case _ => None
```

`expireOn` also invalidates an older in-flight request, so a response started
before the confirmed write cannot repopulate the lookup. Apply it only for
commands whose writes can change that query; unrelated confirmations should
leave the result intact.

## Gotchas

- **Args always sent, result always typed.** The client posts `{args: ...}`
  and the handle decodes `{result: ...}` with the spec's decoder — keep the
  result `derives MarcelCodec`.
- **No optimistic, no patch.** A query never touches local `Db` state; the
  argument-bound resolved value lives only on the handle. There is no
  unqualified result snapshot: always call `resultFor` with the arguments the
  view currently represents.
- **Authorize is real.** The same `access` rule runs server-side before
  `run` (anon → 401, missing scope → 403) — the client `canRun` is UX only.
