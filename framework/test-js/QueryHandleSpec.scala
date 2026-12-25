package marcel.test

import io.circe.Json
import io.circe.syntax.*
import marcel.codec.*
import marcel.core.*
import marcel.policy.*
import marcel.read.*
import marcel.page.*
import marcel.shell.*
import marcel.i18n.{Catalog, CatalogEntry, I18n, Locale, Messages}
import marcel.effects.Clock
import munit.FunSuite
import marcel.i18n.TestMessages

class QueryHandleSpec extends FunSuite:

  final case class SearchArgs(term: String) derives MarcelCodec
  final case class SearchRes(hits: List[String]) derives MarcelCodec
  final case class CountRes(value: Int) derives MarcelCodec

  object SearchQuerySpec extends QuerySpec[Any, Unit, SearchArgs, Unit, SearchRes]:
    def access: AccessRule[Any, Unit, SearchArgs, Unit] = AccessRule.public[Any, SearchArgs]

  object CountQuerySpec extends QuerySpec[Any, Unit, SearchArgs, Unit, CountRes]:
    def access: AccessRule[Any, Unit, SearchArgs, Unit] = AccessRule.public[Any, SearchArgs]

  // Access depends on args (rejects an empty term) so a rerun can be locally rejected while a
  // prior run is still in flight — the last-wins-on-local-reject case.
  object GatedQuerySpec extends QuerySpec[Any, Unit, SearchArgs, Unit, SearchRes]:
    def access: AccessRule[Any, Unit, SearchArgs, Unit] =
      AccessRule.when(
        (a, _) => a.term.nonEmpty,
        OperationError.Permission("EMPTY_TERM", TestMessages.text("empty"))
      )

  private val emptyDb: TypedDb[Any] = TypedDb.detached[Any](Map.empty)

  private def result(hits: String*): SearchRes = SearchRes(hits.toList)

  private def ranQuery: (QueryHandle[Any, Unit, SearchArgs, SearchRes], ClientReqId) =
    val (h, out) = SearchQuerySpec.query.run(SearchArgs("x"), None, emptyDb, ())
    out match
      case PageEffect.Query(_, _, reqId) => (h, reqId)
      case other => fail(s"expected PageEffect.Query, got $other")

  test("run emits PageEffect.Query and sets isLoading"):
    val (h, _) = ranQuery
    assert(h.isLoading)
    assert(h.lastReqId.isDefined)
    assertEquals(h.resolvedArgs, None)
    assertEquals(h.resultFor(SearchArgs("x")), None)

  test("resolve records its originating arguments and clears isLoading"):
    val (h, reqId) = ranQuery
    val resolved = h.resolve(reqId, result("a", "b"))
    assert(!resolved.isLoading)
    assertEquals(resolved.resolvedArgs, Some(SearchArgs("x")))
    assertEquals(resolved.resultFor(SearchArgs("x")), Some(SearchRes(List("a", "b"))))
    assertEquals(resolved.lastReqId, None)
    assertEquals(resolved.lastError, None)

  test("resultFor hides a resolved value for different current arguments"):
    val (h, reqId) = ranQuery
    val resolved = h.resolve(reqId, result("a"))
    assertEquals(resolved.resultFor(SearchArgs("different")), None)

  test("the old unqualified result snapshot is not public"):
    val errors = compileErrors("SearchQuerySpec.query.result")
    assert(errors.contains("value result is not a member"), errors)

  test("generated-app code cannot copy or construct lifecycle state"):
    val copyErrors = compileErrors("SearchQuerySpec.query.copy()")
    assert(copyErrors.contains("value copy is not a member"), copyErrors)

    val constructorErrors = compileErrors(
      """
      new QueryHandle[Any, Unit, SearchArgs, SearchRes](
        SearchQuerySpec.asInstanceOf[QuerySpec[Any, Unit, SearchArgs, Any, SearchRes]],
        None,
        None,
        None
      )
      """
    )
    assert(constructorErrors.contains("cannot be accessed"), constructorErrors)

  test("reject lands the error and clears isLoading"):
    val (h, reqId) = ranQuery
    val rejected = h.reject(
      reqId,
      List(OperationError.Form("SEARCH_DOWN", TestMessages.text("search is down")))
    )
    assert(!rejected.isLoading)
    assertEquals(rejected.lastError, Some("search is down"))
    assertEquals(rejected.resolvedArgs, None)
    assertEquals(rejected.resultFor(SearchArgs("x")), None)

  test("fail lands the transport reason and clears isLoading"):
    val (h, reqId) = ranQuery
    val failed = h.fail(reqId, TestMessages.text("network down"))
    assert(!failed.isLoading)
    assertEquals(failed.lastError, Some("network down"))

  test("reject renders the server's message through the installed catalog"):
    // `lastError` is what a view prints directly, so it must be RENDERED — a Message value that
    // reached the screen unrendered would show `{...}` placeholders.
    val installed = I18n.current
    try
      I18n.install(
        Messages.of(
          Locale.PtBr,
          Catalog(
            Locale.PtBr,
            Map("Search is down" -> CatalogEntry.Text("A busca está fora do ar")),
            Map.empty
          )
        )
      )
      val (h, reqId) = ranQuery
      val rejected = h.reject(
        reqId,
        List(OperationError.Form("SEARCH_DOWN", TestMessages.text("Search is down")))
      )
      assertEquals(rejected.lastError, Some("A busca está fora do ar"))
    finally I18n.install(installed)

  test("a locally rejected run renders its own message too"):
    val installed = I18n.current
    try
      I18n.install(
        Messages.of(
          Locale.PtBr,
          Catalog(Locale.PtBr, Map("empty" -> CatalogEntry.Text("termo vazio")), Map.empty)
        )
      )
      val (h, _) = GatedQuerySpec.query.run(SearchArgs(""), None, emptyDb, ())
      assertEquals(h.lastError, Some("termo vazio"))
    finally I18n.install(installed)

  test("last-wins: a superseded response is dropped"):
    val (h1, reqId1) = ranQuery
    // Re-run while in flight supersedes (no debounce) — lastReqId advances to reqId2.
    val (h2, out2) = h1.run(SearchArgs("xy"), None, emptyDb, ())
    val reqId2 = out2 match
      case PageEffect.Query(_, _, r) => r
      case other => fail(s"expected PageEffect.Query, got $other")
    assertNotEquals(reqId1.value, reqId2.value)
    // The stale (reqId1) response must not land.
    val stale = h2.resolve(reqId1, result("old"))
    assertEquals(stale.resolvedArgs, None)
    assertEquals(stale.resultFor(SearchArgs("xy")), None)
    assert(stale.isLoading)
    // The current (reqId2) response lands.
    val fresh = h2.resolve(reqId2, result("new"))
    assertEquals(fresh.resolvedArgs, Some(SearchArgs("xy")))
    assertEquals(fresh.resultFor(SearchArgs("xy")), Some(SearchRes(List("new"))))
    assertEquals(fresh.resultFor(SearchArgs("x")), None)

  test("last-wins: a locally-rejected rerun drops the prior in-flight response"):
    val (h1, out1) = GatedQuerySpec.query.run(SearchArgs("x"), None, emptyDb, ())
    val reqId1 = out1 match
      case PageEffect.Query(_, _, r) => r
      case other => fail(s"expected PageEffect.Query, got $other")
    assert(h1.isLoading)
    // Rerun with an empty term → locally rejected; must clear lastReqId.
    val (h2, out2) = h1.run(SearchArgs(""), None, emptyDb, ())
    assertEquals(out2, PageEffect.None)
    assert(!h2.isLoading)
    assert(h2.lastError.isDefined)
    assertEquals(h2.lastReqId, None)
    // The earlier in-flight response must no longer land.
    val after = h2.resolve(reqId1, result("stale"))
    assertEquals(after.resolvedArgs, None)
    assertEquals(after.resultFor(SearchArgs("x")), None)

  test("a locally-rejected rerun preserves the prior argument-bound result"):
    val (pending, firstReqId) =
      GatedQuerySpec.query.run(SearchArgs("first"), None, emptyDb, ()) match
        case (handle, PageEffect.Query(_, _, reqId)) => (handle, reqId)
        case (_, other) => fail(s"expected PageEffect.Query, got $other")
    val resolved = pending.resolve(firstReqId, result("first result"))
    val (rejected, out) = resolved.run(SearchArgs(""), None, emptyDb, ())
    assertEquals(out, PageEffect.None)
    assertEquals(rejected.resolvedArgs, Some(SearchArgs("first")))
    assertEquals(
      rejected.resultFor(SearchArgs("first")),
      Some(SearchRes(List("first result")))
    )
    assertEquals(rejected.resultFor(SearchArgs("")), None)

  test("the bound query decoder rejects an incompatible result at the boundary"):
    val (h, reqId) = ranQuery
    val page = Page.Search(SearchModel("x", h))
    val bound = scan.bindQuery(page, reqId).getOrElse(fail("expected bound query"))
    assert(bound.decoder.decodeJson(Json.obj("wrong" -> Json.fromString("shape"))).isLeft)

  object RefreshCatalogCommand extends CommandSpec[Any, Unit, Unit, Unit]:
    def access: AccessRule[Any, Unit, Unit, Unit] = AccessRule.public[Any, Unit]
    def validate(args: Unit, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: Unit, db: TypedDb[Any]): List[EventDraft] = Nil

  private val confirmedRefresh = ConfirmedCommand(
    ClientReqId("refresh-request"),
    RefreshCatalogCommand.name,
    DbPatch.empty(EventId("refresh-event"))
  )

  test("expireOn clears a resolved value after server confirmation"):
    val (h, reqId) = ranQuery
    val expired = h.resolve(reqId, result("old")).expireOn(confirmedRefresh)
    assertEquals(expired.resolvedArgs, None)
    assertEquals(expired.resultFor(SearchArgs("x")), None)

  test("expireOn supersedes an in-flight request"):
    val (h, reqId) = ranQuery
    val expired = h.expireOn(confirmedRefresh)
    assert(!expired.isLoading)
    assertEquals(expired.lastReqId, None)
    val lateResponse = expired.resolve(reqId, result("stale"))
    assert(lateResponse eq expired)
    assertEquals(lateResponse.resolvedArgs, None)

  case class SearchModel(
      term: String,
      search: QueryHandle[Any, Unit, SearchArgs, SearchRes]
  )

  case class DualModel(
      search: QueryHandle[Any, Unit, SearchArgs, SearchRes],
      count: QueryHandle[Any, Unit, SearchArgs, CountRes]
  )

  enum Page:
    case Search(model: SearchModel) extends Page, PublicPage
    case Dual(model: DualModel) extends Page, PublicPage
    case About extends Page, PublicPage

  private val scan: HandleScan[Page] = HandleScan.derived

  test("a bound query updates the current page while preserving newer sibling fields"):
    val (h, reqId) = ranQuery
    val page = Page.Search(SearchModel("x", h))
    val bound = scan.bindQuery(page, reqId).getOrElse(fail("expected bound query"))
    val current = Page.Search(SearchModel("newer term", h))
    val decoded =
      bound.decoder.decodeJson(result("hit").asJson).fold(e => fail(e.toString), identity)
    bound.resolve(current, decoded) match
      case Page.Search(m) =>
        assertEquals(m.term, "newer term")
        assertEquals(m.search.resolvedArgs, Some(SearchArgs("x")))
        assertEquals(m.search.resultFor(SearchArgs("x")), Some(SearchRes(List("hit"))))
        assert(!m.search.isLoading)
      case other => fail(s"expected Page.Search, got $other")

  test("a query failure lands only on its owning handle"):
    val (h, reqId) = ranQuery
    val current = Page.Search(SearchModel("newer term", h))
    scan
      .transform(
        current,
        HandleEvent.Fail(reqId, TestMessages.text("unreadable result"))
      ) match
      case Page.Search(model) =>
        assertEquals(model.term, "newer term")
        assert(!model.search.isLoading)
        assertEquals(model.search.lastError, Some("unreadable result"))
      case other => fail(s"expected Page.Search, got $other")

  test("a foreign reqId cannot bind a query updater"):
    val (h, _) = ranQuery
    val page = Page.Search(SearchModel("x", h))
    assertEquals(scan.bindQuery(page, ClientReqId("someone-else")), None)

  test("a bound query ignores a completion after navigation to another page case"):
    val (h, reqId) = ranQuery
    val bound = scan
      .bindQuery(Page.Search(SearchModel("x", h)), reqId)
      .getOrElse(fail("expected bound query"))
    val decoded =
      bound.decoder.decodeJson(result("late").asJson).fold(e => fail(e.toString), identity)
    assertEquals(bound.resolve(Page.About, decoded), Page.About)

  test("a query failure is ignored after navigation"):
    val (_, reqId) = ranQuery
    assertEquals(
      scan.transform(
        Page.About,
        HandleEvent.Fail(reqId, TestMessages.text("unreadable result"))
      ),
      Page.About
    )

  test("a bound query cannot overwrite a handle superseded on the current page"):
    val (first, firstReqId) = ranQuery
    val original = Page.Search(SearchModel("x", first))
    val bound = scan.bindQuery(original, firstReqId).getOrElse(fail("expected bound query"))
    val (second, _) = first.run(SearchArgs("new"), None, emptyDb, ())
    val current = Page.Search(SearchModel("new", second))
    val decoded =
      bound.decoder.decodeJson(result("stale").asJson).fold(e => fail(e.toString), identity)
    bound.resolve(current, decoded) match
      case Page.Search(model) =>
        assert(model.search.isLoading)
        assertEquals(model.search.resolvedArgs, None)
        assertEquals(model.search.resultFor(SearchArgs("new")), None)
      case other => fail(s"expected Page.Search, got $other")

  test("a stale failure cannot fail a superseding query"):
    val (first, firstReqId) = ranQuery
    val (second, _) = first.run(SearchArgs("new"), None, emptyDb, ())
    val current = Page.Search(SearchModel("newer term", second))
    scan
      .transform(
        current,
        HandleEvent.Fail(firstReqId, TestMessages.text("unreadable result"))
      ) match
      case Page.Search(model) =>
        assertEquals(model.term, "newer term")
        assert(model.search.isLoading)
        assertEquals(model.search.lastError, None)
      case other => fail(s"expected Page.Search, got $other")

  test("heterogeneous query results update only the handle that owns the request"):
    val (search, _) = ranQuery
    val (count, effect) = CountQuerySpec.query.run(SearchArgs("x"), None, emptyDb, ())
    val countReqId = effect match
      case PageEffect.Query(_, _, reqId) => reqId
      case other => fail(s"expected PageEffect.Query, got $other")
    val page = Page.Dual(DualModel(search, count))
    val bound = scan.bindQuery(page, countReqId).getOrElse(fail("expected count query"))
    val decoded = bound.decoder.decodeJson(CountRes(3).asJson).fold(e => fail(e.toString), identity)
    bound.resolve(page, decoded) match
      case Page.Dual(model) =>
        assert(model.search.isLoading)
        assertEquals(model.search.resultFor(SearchArgs("x")), None)
        assertEquals(model.count.resultFor(SearchArgs("x")), Some(CountRes(3)))
      case other => fail(s"expected Page.Dual, got $other")
