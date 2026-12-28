package marcel.test

import cats.effect.IO
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import marcel.core.*
import marcel.handlers.{LiveQueryEvaluator, LiveQueryFault}
import marcel.read.{CommittedState, LiveQueryKey}
import marcel.runtime.PublishedState
import marcel.server.AnonymousAnswers
import marcel.sync.{PublishedPosition, PublishedRevision}
import munit.CatsEffectSuite

import java.util.concurrent.CountDownLatch
import java.util.concurrent.atomic.AtomicInteger

class AnonymousAnswersSpec extends CatsEffectSuite:
  private val dishes = EntityName("Dish")
  private val menus = EntityName("Menu")

  private def stateOf(rows: RawDb): PublishedState =
    PublishedState(
      CommittedState(rows, EventId.logStart, None),
      PublishedPosition("spec", PublishedRevision.zero)
    )

  private def named(name: String): Map[Ref, EntityInstance] =
    Map(Ref("only") -> Map("name" -> name.asJson))

  private def key(name: String): LiveQueryKey = LiveQueryKey.of(QueryName(name), Json.obj())

  /** Counts the runs of an evaluator that answers with the names of the dishes. */
  private final class Dishes(whileRunning: => Unit = ()) extends LiveQueryEvaluator:
    val runs = AtomicInteger()
    def apply(
        key: LiveQueryKey,
        subject: Option[RefTo[marcel.entity.User]],
        db: marcel.read.TypedDb[Any]
    ) =
      val _ = runs.incrementAndGet()
      assertEquals(subject, None)
      whileRunning
      key.name.value match
        case "Refused" => Left(LiveQueryFault.AccessDenied)
        case "Broken" => Left(LiveQueryFault.HandlerError(RuntimeException("bug")))
        case "Unknown" => Left(LiveQueryFault.UnknownQuery)
        case "Everything" => Right(db.rawDb.size.asJson)
        case _ => Right(db.rawDb(dishes).values.flatMap(_("name").asString).toList.asJson)

  test("a result holds until a commit changes an entity it read"):
    val evaluator = Dishes()
    val answers = AnonymousAnswers(capacity = 10, evaluator)
    val soup = Map(dishes -> named("Soup"), menus -> named("Lunch"))
    val states = List(
      soup,
      soup,
      soup.updated(menus, named("Dinner")),
      soup.updated(dishes, named("Bread"))
    ).map(stateOf)
    val seen = states.map(state => answers.resultAt(state)(key("Dishes")) -> evaluator.runs.get)
    assertEquals(
      seen,
      List("Soup" -> 1, "Soup" -> 1, "Soup" -> 1, "Bread" -> 2)
        .map((name, runs) => Some(List(name).asJson) -> runs)
    )

  test("a query that reads the whole database runs again after any commit"):
    val evaluator = Dishes()
    val answers = AnonymousAnswers(capacity = 10, evaluator)
    val rows: RawDb = Map(dishes -> named("Soup"))
    val first = stateOf(rows)
    val seen = List(first, first, stateOf(rows)).map { state =>
      val _ = answers.resultAt(state)(key("Everything"))
      evaluator.runs.get
    }
    assertEquals(seen, List(1, 1, 2))

  test("a refusal has no result, and a failure is thrown, each without a second run"):
    val evaluator = Dishes()
    val answers = AnonymousAnswers(capacity = 10, evaluator).resultAt(stateOf(Map.empty))
    assertEquals(List.fill(2)(answers(key("Refused"))), List(None, None))
    val failures =
      List("Broken", "Broken", "Unknown").map(name => intercept[Exception](answers(key(name))))
    assertEquals(
      failures.map(_.getMessage),
      List("bug", "bug", "live query Unknown did not run: UnknownQuery")
    )
    assertEquals(evaluator.runs.get, 3)

  test("the least recently used result leaves first"):
    val evaluator = Dishes()
    val answers =
      AnonymousAnswers(capacity = 2, evaluator).resultAt(stateOf(Map(dishes -> named("Soup"))))
    List("a", "b", "a", "c").foreach(name => answers(key(name)))
    assertEquals(evaluator.runs.get, 3)
    val _ = answers(key("a"))
    assertEquals(evaluator.runs.get, 3)
    val _ = answers(key("b"))
    assertEquals(evaluator.runs.get, 4)

  test("pages that ask at once share one run"):
    val end = CountDownLatch(1)
    val evaluator = Dishes(end.await())
    val answers = AnonymousAnswers(capacity = 2, evaluator)
    val state = stateOf(Map(dishes -> named("Soup")))
    for
      asking <- List.fill(8)(IO.blocking(answers.resultAt(state)(key("Dishes")))).parSequence.start
      _ <- IO.blocking {
        while evaluator.runs.get == 0 do Thread.sleep(5)
        end.countDown()
      }
      results <- asking.joinWithNever
    yield
      assertEquals(results.toSet, Set(Option(List("Soup").asJson)))
      assertEquals(evaluator.runs.get, 1)
