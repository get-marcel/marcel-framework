package marcel.test

import cats.effect.IO
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import marcel.core.*
import marcel.handlers.{AdmittedLiveQuery, LiveQueryAdmission, LiveQueryFault}
import marcel.read.{CommittedState, LiveQueryKey}
import marcel.runtime.PublishedState
import marcel.server.AnonymousAnswers
import marcel.sync.{PublishedPosition, PublishedRevision}
import munit.CatsEffectSuite

import java.util.concurrent.CountDownLatch
import java.util.concurrent.atomic.{AtomicInteger, AtomicReference}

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

  /** Answers with the names of the dishes, and counts its runs. */
  private final class Dishes(whileRunning: => Unit = ()) extends LiveQueryAdmission:
    val runs = AtomicInteger()
    val proof = AtomicReference(Option("open"))
    def apply(
        key: LiveQueryKey,
        subject: Option[RefTo[marcel.entity.User]],
        db: marcel.read.TypedDb[Any]
    ) =
      assertEquals(subject, None)
      if key.name.value == "Unknown" then Left(LiveQueryFault.UnknownQuery)
      else
        proof.get
          .toRight(LiveQueryFault.AccessDenied)
          .map(proof =>
            AdmittedLiveQuery(
              proof,
              from =>
                val _ = runs.incrementAndGet()
                whileRunning
                key.name.value match
                  case "Broken" => Left(LiveQueryFault.HandlerError(RuntimeException("bug")))
                  case "Everything" => Right(from.rawDb.size.asJson)
                  case "Proof" => Right(proof.asJson)
                  case "Longest" => Right(("x" * (AnonymousAnswers.MaxHeldLength - 2)).asJson)
                  case "TooLong" => Right(("x" * (AnonymousAnswers.MaxHeldLength - 1)).asJson)
                  case _ =>
                    Right(from.rawDb(dishes).values.flatMap(_("name").asString).toList.asJson)
            )
          )

  /** The result at each state in turn, with the runs it took so far. */
  private def seenAt(query: String, states: PublishedState*): List[(Option[Json], Int)] =
    val admission = Dishes()
    // Lazy, so that each state is asked before the answers move on.
    LazyList
      .from(states.tail)
      .scanLeft(AnonymousAnswers.at(states.head, admission))(_.movedTo(_))
      .map(_.resultOf(key(query)) -> admission.runs.get)
      .toList

  test("a result holds until a commit changes an entity it read"):
    val soup = Map(dishes -> named("Soup"), menus -> named("Lunch"))
    val states = List(
      soup,
      soup,
      soup.updated(menus, named("Dinner")),
      soup.updated(dishes, named("Bread"))
    ).map(stateOf)
    assertEquals(
      seenAt("Dishes", states*),
      List("Soup" -> 1, "Soup" -> 1, "Soup" -> 1, "Bread" -> 2)
        .map((name, runs) => Some(List(name).asJson) -> runs)
    )

  test("a query that reads the whole database runs again after any commit"):
    val rows: RawDb = Map(dishes -> named("Soup"))
    val first = stateOf(rows)
    assertEquals(seenAt("Everything", first, first, stateOf(rows)).map(_._2), List(1, 1, 2))

  test("access is decided for every page, and a result is for the proof it was given"):
    val admission = Dishes()
    val answers = AnonymousAnswers.at(stateOf(Map.empty), admission)
    val seen = List(None, Some("day"), None, Some("day"), Some("night")).map { proof =>
      admission.proof.set(proof)
      answers.resultOf(key("Proof")) -> admission.runs.get
    }
    assertEquals(
      seen,
      List(None -> 0, Some("day") -> 1, None -> 1, Some("day") -> 1, Some("night") -> 2)
        .map((result, runs) => result.map(_.asJson) -> runs)
    )

  test("a failure names its query, keeps the stack of its cause and does not run again"):
    val admission = Dishes()
    val answers = AnonymousAnswers.at(stateOf(Map.empty), admission)
    val failures = List("Broken", "Broken", "Unknown")
      .map(name => intercept[IllegalStateException](answers.resultOf(key(name))))
    assertEquals(
      failures.map(_.getMessage),
      List.fill(2)("live query Broken failed: java.lang.RuntimeException: bug") :+
        "live query Unknown did not run: UnknownQuery"
    )
    assertEquals(failures.head.getStackTrace.toList, failures.head.getCause.getStackTrace.toList)
    assertEquals(admission.runs.get, 1)

  test("the least recently used result leaves first"):
    val admission = Dishes()
    val answers = AnonymousAnswers.at(stateOf(Map(dishes -> named("Soup"))), admission)
    def runsAfter(name: String): Int =
      val _ = answers.resultOf(key(name))
      admission.runs.get
    val full = AnonymousAnswers.MaxHeld
    assertEquals((1 to full).map(n => runsAfter(n.toString)).last, full)
    assertEquals(
      List("1", "one more", "1", "2").map(runsAfter),
      List(full, full + 1, full + 1, full + 2)
    )

  test("a result over the length limit is not held"):
    val state = stateOf(Map.empty)
    assertEquals(
      List("Longest", "TooLong").map(seenAt(_, state, state).map(_._2)),
      List(List(1, 1), List(1, 2))
    )

  test("pages that ask at once share one run, which a later state does not wait for"):
    val end = CountDownLatch(1)
    val admission = Dishes(end.await())
    val answers = AnonymousAnswers.at(stateOf(Map(dishes -> named("Soup"))), admission)
    for
      asking <- List.fill(8)(IO.blocking(answers.resultOf(key("Dishes")))).parSequence.start
      later <- IO.blocking {
        while admission.runs.get == 0 do Thread.sleep(5)
        val later = answers.movedTo(stateOf(Map(dishes -> named("Bread"))))
        end.countDown()
        later.resultOf(key("Dishes"))
      }
      results <- asking.joinWithNever
    yield
      assertEquals(results.toSet, Set(Option(List("Soup").asJson)))
      assertEquals(later, Some(List("Bread").asJson))
      assertEquals(admission.runs.get, 2)
