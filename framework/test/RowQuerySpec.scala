package marcel.test

import marcel.codec.{EnumCodec, MarcelCodec}
import marcel.core.*
import marcel.entity.*
import marcel.read.{CommittedState, RowFilter, StoredScalar, TypedDb}
import marcel.rules.InvariantSet
import marcel.runtime.db.{EntityTable, EntityTableRepo, EntityTables, RowQuery}
import marcel.values.{Email, MoneyCents, PositiveDuration, PositiveInt, YearWeek}

import cats.effect.IO
import cats.effect.std.Mutex
import cats.effect.unsafe.implicits.global
import io.circe.Json
import io.circe.syntax.*
import munit.FunSuite

import java.sql.{Connection, DriverManager}
import java.time.{Instant, LocalDate, LocalTime, YearMonth}
import scala.collection.immutable.TreeSet
import scala.compiletime.testing.typeCheckErrors
import scala.util.{Random, Using}

class RowQuerySpec extends FunSuite:
  import RowQuerySpec.*

  private val task = MarcelEntity.of[Task]

  private val storedRows: List[Json] =
    val random = Random(748)
    def maybe[V](value: => V): Option[V] = Option.when(random.nextInt(3) > 0)(value)
    val tasks = List.tabulate(600) { index =>
      Task(
        id = RefTo[Task](s"task-$index"),
        createdAt = noon.plusSeconds(random.nextInt(5) - 2L),
        updatedAt = noon,
        title = random
          .shuffle(
            List(
              "",
              "a",
              "A",
              "é",
              "it's",
              "null",
              "Ana%_",
              "ana",
              "Conceição",
              "😀ana",
              "e\u0301",
              "a\u0000ana"
            )
          )
          .head,
        status = Status.fromOrdinal(random.nextInt(Status.values.length)),
        priority = random.nextInt(5) - 2,
        points = random.nextInt(4) * 1_000_000_000_000L,
        ratio = random.shuffle(List(-1.0, -0.5, 0.0, 0.5, 1.0, largeRatio)).head,
        isDone = random.nextBoolean(),
        dueOn = random
          .shuffle(
            List(24, 25, 26, 27).map(LocalDate.of(2026, 12, _)) ++ List(firstDate, lastDate)
          )
          .head,
        opensAt = LocalTime.of(8 + random.nextInt(3), 0),
        quantity = PositiveInt.unsafe(1 + random.nextInt(3)),
        price = MoneyCents.unsafe["USD"](random.nextInt(3) * 100L),
        ownerId = maybe(RefTo[User](s"user-${random.nextInt(3)}")),
        remindAt = maybe(noon.plusSeconds(random.nextInt(5) - 2L)),
        email = maybe(Email.unsafe(s"person${random.nextInt(3)}@example.com")),
        estimate = maybe(random.nextInt(4)),
        isPinned = maybe(random.nextBoolean()),
        score = maybe(random.nextInt(3) / 2.0),
        length = minutes(1 + random.nextInt(3)),
        pause = maybe(minutes(1 + random.nextInt(3))),
        month = random.shuffle(List(YearMonth.of(2026, 5), YearMonth.of(10000, 6))).head,
        week = YearWeek.unsafe(s"2026-W5${random.nextInt(3)}"),
        nickname = maybe(random.shuffle(List("", "a", "ana", "Ana")).head)
      )
    }
    val looselyStored = Json.obj(
      "id" -> "task-loose".asJson,
      "opensAt" -> "09:00".asJson,
      "email" -> " Person1@Example.com".asJson
    )
    tasks.head.asJson.deepMerge(looselyStored) :: tasks.map(_.asJson)

  private val rows: List[Task] = storedRows.map(_.as[Task].fold(throw _, identity))

  private val database = FunFixture[Connection](
    setup = _ =>
      val connection = DriverManager.getConnection("jdbc:sqlite::memory:")
      connection.setAutoCommit(false)
      Using.resource(connection.createStatement())(
        _.execute("CREATE TABLE events (seq INTEGER PRIMARY KEY)"): Unit
      )
      val stored = storedRows.map { row =>
        Ref(row.hcursor.get[String]("id").fold(throw _, identity)) -> row.asObject.get.toMap
      }.toMap
      val state = CommittedState(Map(task.name -> stored), EventId("last"), None)
      val tables =
        EntityTables.of(List(task), Nil, InvariantSet.empty, Right(TestBuild("test")))
      Mutex[IO]
        .map(EntityTableRepo.over(tables, connection, _))
        .flatMap(fillTables(_, state))
        .void
        .unsafeRunSync()
      connection
    ,
    teardown = _.close()
  )

  private def selected(connection: Connection, filter: RowFilter[Task]): List[String] =
    val query = RowQuery.select(EntityTable(task, Nil, None), RowFilter.condition(filter))
    Using.resource(connection.prepareStatement(query.sql)) { statement =>
      query.parameters.zipWithIndex.foreach { (parameter, index) =>
        parameter match
          case StoredScalar.Text(value) => statement.setString(index + 1, value)
          case StoredScalar.Integer(value) => statement.setLong(index + 1, value)
          case StoredScalar.Real(value) => statement.setDouble(index + 1, value)
      }
      Using.resource(statement.executeQuery()) { found =>
        Iterator.continually(found).takeWhile(_.next()).map(_.getString("id")).toList
      }
    }

  private val owner = RefTo[User]("user-1")
  private val someOwner: Option[RefTo[User]] = Some(owner)
  private val noOwner: Option[RefTo[User]] = None
  private val limit = 1
  private val zero = 0
  private val thisWeek = YearWeek.unsafe("2026-W52")
  private val includesAll = false
  private val ignoringCase = TreeSet("a")(using Ordering.by((text: String) => text.toLowerCase))
  private val insideMillisecond = noon.plusNanos(500_000)
  private val people = Set(owner, RefTo[User]("user-2"))

  private final case class Sameness(
      name: String,
      matchesInScala: Task => Boolean,
      filter: RowFilter[Task]
  )

  private val filters: List[Sameness] = List(
    Sameness("text equality", _.title == "a", _.title == "a"),
    Sameness("text with a quote", _.title == "it's", _.title == "it's"),
    Sameness("empty text", _.title == "", _.title == ""),
    Sameness("text inequality", _.title != "é", _.title != "é"),
    Sameness("enum equality", _.status == Status.Open, _.status == Status.Open),
    Sameness("enum inequality", _.status != Status.Open, _.status != Status.Open),
    Sameness("Int order", _.priority < limit, _.priority < limit),
    Sameness("Int order, bound included", _.priority >= limit, _.priority >= limit),
    Sameness("Long against Int", _.points >= 1, _.points >= 1),
    Sameness("Long equal to an Int", _.points == zero, _.points == zero),
    Sameness("Long equality", _.points == 1_000_000_000_000L, _.points == 1_000_000_000_000L),
    Sameness("Double order", _.ratio <= -0.5, _.ratio <= -0.5),
    Sameness("Double equal to an Int", _.ratio == limit, _.ratio == limit),
    Sameness("Boolean field", _.isDone, _.isDone),
    Sameness("negated Boolean field", task => !task.isDone, task => !task.isDone),
    Sameness("Boolean equality", _.isDone == false, _.isDone == false),
    Sameness(
      "condition compared with a Boolean",
      task => (task.priority > 0) == includesAll,
      task => (task.priority > 0) == includesAll
    ),
    Sameness("instant before", _.createdAt.isBefore(noon), _.createdAt.isBefore(noon)),
    Sameness(
      "instant not after",
      task => !task.createdAt.isAfter(noon),
      task => !task.createdAt.isAfter(noon)
    ),
    Sameness(
      "date after",
      _.dueOn.isAfter(LocalDate.of(2026, 12, 25)),
      _.dueOn.isAfter(LocalDate.of(2026, 12, 25))
    ),
    Sameness(
      "date equality",
      _.dueOn == LocalDate.of(2026, 12, 25),
      _.dueOn == LocalDate.of(2026, 12, 25)
    ),
    Sameness(
      "primitive equality",
      _.quantity == PositiveInt.unsafe(2),
      _.quantity == PositiveInt.unsafe(2)
    ),
    Sameness("primitive value order", _.quantity.value > 1, _.quantity.value > 1),
    Sameness("money value order", _.price.value >= 100L, _.price.value >= 100L),
    Sameness("duration equality", _.length == minutes(2), _.length == minutes(2)),
    Sameness(
      "duration order",
      _.length.millis > minutes(1).millis,
      _.length.millis > minutes(1).millis
    ),
    Sameness(
      "optional duration order",
      _.pause.exists(_.millis <= 120_000),
      _.pause.exists(_.millis <= 120_000)
    ),
    Sameness("own id", _.id == RefTo[Task]("task-7"), _.id == RefTo[Task]("task-7")),
    Sameness("absent", _.ownerId.isEmpty, _.ownerId.isEmpty),
    Sameness("present", _.ownerId.isDefined, _.ownerId.isDefined),
    Sameness("nonEmpty", _.ownerId.nonEmpty, _.ownerId.nonEmpty),
    Sameness("optional contains", _.ownerId.contains(owner), _.ownerId.contains(owner)),
    Sameness(
      "optional not contains",
      task => !task.ownerId.contains(owner),
      task => !task.ownerId.contains(owner)
    ),
    Sameness("optional equals Some", _.ownerId == Some(owner), _.ownerId == Some(owner)),
    Sameness("optional equals None", _.ownerId == None, _.ownerId == None),
    Sameness("optional equals an Option", _.ownerId == someOwner, _.ownerId == someOwner),
    Sameness("optional differs from an Option", _.ownerId != someOwner, _.ownerId != someOwner),
    Sameness("optional equals an empty Option", _.ownerId == noOwner, _.ownerId == noOwner),
    Sameness("optional differs from an empty Option", _.ownerId != noOwner, _.ownerId != noOwner),
    Sameness(
      "optional email",
      _.email.contains(Email.unsafe("person1@example.com")),
      _.email.contains(Email.unsafe("person1@example.com"))
    ),
    Sameness("exists", _.remindAt.exists(_.isBefore(noon)), _.remindAt.exists(_.isBefore(noon))),
    Sameness(
      "negated exists",
      task => !task.remindAt.exists(_.isBefore(noon)),
      task => !task.remindAt.exists(_.isBefore(noon))
    ),
    Sameness(
      "exists over a negation",
      _.estimate.exists(hours => !(hours > 1)),
      _.estimate.exists(hours => !(hours > 1))
    ),
    Sameness(
      "exists over a range",
      _.estimate.exists(hours => hours > 0 && hours < 3),
      _.estimate.exists(hours => hours > 0 && hours < 3)
    ),
    Sameness(
      "exists reading the row",
      task => task.estimate.exists(hours => hours > 1 && task.isDone),
      task => task.estimate.exists(hours => hours > 1 && task.isDone)
    ),
    Sameness(
      "exists on a flag",
      _.isPinned.exists(pinned => pinned),
      _.isPinned.exists(pinned => pinned)
    ),
    Sameness(
      "negated exists on a flag",
      task => !task.isPinned.exists(pinned => !pinned),
      task => !task.isPinned.exists(pinned => !pinned)
    ),
    Sameness("forall", _.estimate.forall(_ > 1), _.estimate.forall(_ > 1)),
    Sameness(
      "negated forall",
      task => !task.estimate.forall(_ > 1),
      task => !task.estimate.forall(_ > 1)
    ),
    Sameness("in a list", task => List("a", "é").contains(task.title), _.title.in(List("a", "é"))),
    Sameness(
      "not in a list",
      task => !List("a", "é").contains(task.title),
      task => !task.title.in(List("a", "é"))
    ),
    Sameness(
      "in an empty set",
      task => Set.empty[Status].contains(task.status),
      _.status.in(Set.empty[Status])
    ),
    Sameness("not in an empty set", _ => true, task => !task.status.in(Set.empty[Status])),
    Sameness("in an Option", task => Option("A").contains(task.title), _.title.in(Option("A"))),
    Sameness(
      "in a sorted set, by equality",
      task => ignoringCase.toList.contains(task.title),
      _.title.in(ignoringCase)
    ),
    Sameness("in a range", task => (0 to 1).contains(task.priority), _.priority.in(0 to 1)),
    Sameness(
      "optional in a set",
      _.ownerId.exists(people.contains(_)),
      _.ownerId.exists(_.in(people))
    ),
    Sameness(
      "not an optional in a set",
      task => !task.ownerId.exists(people.contains(_)),
      task => !task.ownerId.exists(_.in(people))
    ),
    Sameness(
      "a chosen condition",
      task => if includesAll then task.isDone else task.priority == limit,
      task => if includesAll then task.isDone else task.priority == limit
    ),
    Sameness(
      "date before every later date",
      _.dueOn.isBefore(LocalDate.MAX),
      _.dueOn.isBefore(LocalDate.MAX)
    ),
    Sameness(
      "date after a date past year 9999",
      _.dueOn.isAfter(LocalDate.MAX),
      _.dueOn.isAfter(LocalDate.MAX)
    ),
    Sameness(
      "date before a date below year 0",
      _.dueOn.isBefore(LocalDate.MIN),
      _.dueOn.isBefore(LocalDate.MIN)
    ),
    Sameness(
      "date after every earlier date",
      _.dueOn.isAfter(LocalDate.MIN),
      _.dueOn.isAfter(LocalDate.MIN)
    ),
    Sameness(
      "date before the last stored date",
      _.dueOn.isBefore(lastDate),
      _.dueOn.isBefore(lastDate)
    ),
    Sameness(
      "date after the first stored date",
      _.dueOn.isAfter(firstDate),
      _.dueOn.isAfter(firstDate)
    ),
    Sameness(
      "date equal to an unstorable date",
      _.dueOn == LocalDate.MAX,
      _.dueOn == LocalDate.MAX
    ),
    Sameness(
      "instant before Instant.MAX",
      _.createdAt.isBefore(Instant.MAX),
      _.createdAt.isBefore(Instant.MAX)
    ),
    Sameness(
      "instant after Instant.MAX",
      _.createdAt.isAfter(Instant.MAX),
      _.createdAt.isAfter(Instant.MAX)
    ),
    Sameness(
      "instant before Instant.MIN",
      _.createdAt.isBefore(Instant.MIN),
      _.createdAt.isBefore(Instant.MIN)
    ),
    Sameness(
      "instant after Instant.MIN",
      _.createdAt.isAfter(Instant.MIN),
      _.createdAt.isAfter(Instant.MIN)
    ),
    Sameness(
      "instant equal to Instant.MAX",
      _.createdAt == Instant.MAX,
      _.createdAt == Instant.MAX
    ),
    Sameness(
      "optional instant before Instant.MAX",
      _.remindAt.exists(_.isBefore(Instant.MAX)),
      _.remindAt.exists(_.isBefore(Instant.MAX))
    ),
    Sameness(
      "not an optional instant before Instant.MAX",
      task => !task.remindAt.exists(_.isBefore(Instant.MAX)),
      task => !task.remindAt.exists(_.isBefore(Instant.MAX))
    ),
    Sameness(
      "instant before a part of a millisecond",
      _.createdAt.isBefore(insideMillisecond),
      _.createdAt.isBefore(insideMillisecond)
    ),
    Sameness(
      "instant not before a part of a millisecond",
      task => !task.createdAt.isBefore(insideMillisecond),
      task => !task.createdAt.isBefore(insideMillisecond)
    ),
    Sameness(
      "instant after a part of a millisecond",
      _.createdAt.isAfter(insideMillisecond),
      _.createdAt.isAfter(insideMillisecond)
    ),
    Sameness(
      "instant equal to a part of a millisecond",
      _.createdAt == insideMillisecond,
      _.createdAt == insideMillisecond
    ),
    Sameness(
      "instant different from a part of a millisecond",
      _.createdAt != insideMillisecond,
      _.createdAt != insideMillisecond
    ),
    Sameness(
      "optional instant contains a part of a millisecond",
      _.remindAt.contains(insideMillisecond),
      _.remindAt.contains(insideMillisecond)
    ),
    Sameness(
      "instants with a part of a millisecond",
      task => Set(noon, insideMillisecond).contains(task.createdAt),
      _.createdAt.in(Set(noon, insideMillisecond))
    ),
    Sameness(
      "Double below infinity",
      _.ratio < Double.PositiveInfinity,
      _.ratio < Double.PositiveInfinity
    ),
    Sameness(
      "Double above infinity",
      _.ratio >= Double.PositiveInfinity,
      _.ratio >= Double.PositiveInfinity
    ),
    Sameness(
      "Double above negative infinity",
      _.ratio > Double.NegativeInfinity,
      _.ratio > Double.NegativeInfinity
    ),
    Sameness(
      "Double below negative infinity",
      _.ratio <= Double.NegativeInfinity,
      _.ratio <= Double.NegativeInfinity
    ),
    Sameness(
      "Double equal to infinity",
      _.ratio == Double.PositiveInfinity,
      _.ratio == Double.PositiveInfinity
    ),
    Sameness("Double below NaN", _.ratio < Double.NaN, _.ratio < Double.NaN),
    Sameness(
      "Double not below NaN",
      task => !(task.ratio < Double.NaN),
      task => !(task.ratio < Double.NaN)
    ),
    Sameness("Double equal to NaN", _.ratio == Double.NaN, _.ratio == Double.NaN),
    Sameness("Double different from NaN", _.ratio != Double.NaN, _.ratio != Double.NaN),
    Sameness("Double equal to negative zero", _.ratio == -0.0, _.ratio == -0.0),
    Sameness("large Double equality", _.ratio == largeRatio, _.ratio == largeRatio),
    Sameness("large Double order", _.ratio >= largeRatio, _.ratio >= largeRatio),
    Sameness(
      "optional Double contains NaN",
      _.score.contains(Double.NaN),
      _.score.contains(Double.NaN)
    ),
    Sameness(
      "optional Double differs from NaN",
      _.score != Some(Double.NaN),
      _.score != Some(Double.NaN)
    ),
    Sameness(
      "optional Double below infinity",
      _.score.exists(_ < Double.PositiveInfinity),
      _.score.exists(_ < Double.PositiveInfinity)
    ),
    Sameness(
      "Double in a list with NaN and zero",
      task => List(Double.NaN, -0.0, 0.5).contains(task.ratio),
      _.ratio.in(List(Double.NaN, -0.0, 0.5))
    ),
    Sameness("time equality", _.opensAt == LocalTime.of(9, 0), _.opensAt == LocalTime.of(9, 0)),
    Sameness(
      "time in a set",
      task => Set(LocalTime.of(8, 0), LocalTime.of(9, 0)).contains(task.opensAt),
      _.opensAt.in(Set(LocalTime.of(8, 0), LocalTime.of(9, 0)))
    ),
    Sameness("text starts with", _.title.startsWith("a"), _.title.startsWith("a")),
    Sameness(
      "text does not start with",
      task => !task.title.startsWith("a"),
      task => !task.title.startsWith("a")
    ),
    Sameness("text starts with an accent", _.title.startsWith("é"), _.title.startsWith("é")),
    Sameness(
      "text starts with a combining accent",
      _.title.startsWith("e\u0301"),
      _.title.startsWith("e\u0301")
    ),
    Sameness("text starts with an emoji", _.title.startsWith("😀"), _.title.startsWith("😀")),
    Sameness("text starts with nothing", _.title.startsWith(""), _.title.startsWith("")),
    Sameness("text ends with", _.title.endsWith("na"), _.title.endsWith("na")),
    Sameness(
      "text ends with more than it holds",
      _.title.endsWith("Mariana"),
      _.title.endsWith("Mariana")
    ),
    Sameness("text ends with wildcards", _.title.endsWith("%_"), _.title.endsWith("%_")),
    Sameness("text ends after an emoji", _.title.endsWith("😀ana"), _.title.endsWith("😀ana")),
    Sameness("text ends with nothing", _.title.endsWith(""), _.title.endsWith("")),
    Sameness("text contains", _.title.contains("na"), _.title.contains("na")),
    Sameness("text contains accents", _.title.contains("çã"), _.title.contains("çã")),
    Sameness("text contains a quote", _.title.contains("'"), _.title.contains("'")),
    Sameness("text contains a wildcard", _.title.contains("%"), _.title.contains("%")),
    Sameness("text contains nothing", _.title.contains(""), _.title.contains("")),
    Sameness("text is empty", _.title.isEmpty, _.title.isEmpty),
    Sameness("text is not empty", _.title.nonEmpty, _.title.nonEmpty),
    Sameness(
      "optional text starts with",
      _.nickname.exists(_.startsWith("a")),
      _.nickname.exists(_.startsWith("a"))
    ),
    Sameness(
      "optional text does not start with",
      task => !task.nickname.exists(_.startsWith("a")),
      task => !task.nickname.exists(_.startsWith("a"))
    ),
    Sameness(
      "optional text contains nothing",
      _.nickname.exists(_.contains("")),
      _.nickname.exists(_.contains(""))
    ),
    Sameness(
      "optional text is absent or empty",
      _.nickname.forall(_.isEmpty),
      _.nickname.forall(_.isEmpty)
    ),
    Sameness(
      "primitive text ends with",
      _.email.exists(_.value.endsWith("1@example.com")),
      _.email.exists(_.value.endsWith("1@example.com"))
    ),
    Sameness(
      "own id starts with",
      _.id.value.startsWith("task-1"),
      _.id.value.startsWith("task-1")
    ),
    Sameness(
      "nested",
      task =>
        !(task.ownerId.contains(owner) || task.isDone && task.priority < limit) &&
          (task.status == Status.Closed || task.email.isEmpty),
      task =>
        !(task.ownerId.contains(owner) || task.isDone && task.priority < limit) &&
          (task.status == Status.Closed || task.email.isEmpty)
    ),
    Sameness(
      "month past year 9999",
      _.month == YearMonth.of(10000, 6),
      _.month == YearMonth.of(10000, 6)
    ),
    Sameness("week equality", _.week == thisWeek, _.week == thisWeek),
    Sameness("text after a NUL", _.title.endsWith("\u0000ana"), _.title.endsWith("\u0000ana")),
    Sameness(
      "large Double in a list",
      task => List(largeRatio, 0.5).contains(task.ratio),
      _.ratio.in(List(largeRatio, 0.5))
    ),
    Sameness(
      "more values than SQLite takes parameters",
      task => task.priority >= 0,
      _.priority.in(0 to 300_000)
    )
  )

  filters.foreach { case Sameness(name, matchesInScala, filter) =>
    database.test(s"the same rows in Scala, in memory and in SQLite: $name") { connection =>
      val expectedIds = rows.filter(matchesInScala).map(_.id.value).sorted
      assertEquals(
        rows.filter(RowFilter.condition(filter).isMet).map(_.id.value).sorted,
        expectedIds
      )
      assertEquals(selected(connection, filter).sorted, expectedIds)
    }
  }

  test("values reach SQLite as parameters, never as SQL text"):
    val query =
      RowQuery.select(
        EntityTable(task, Nil, None),
        RowFilter.condition[Task](_.title == "x' OR 1=1 --")
      )
    assert(!query.sql.contains("OR 1=1"), query.sql)
    assertEquals(query.parameters, List(StoredScalar.Text("x' OR 1=1 --")))

  database.test("a filter may join thousands of conditions"): connection =>
    val ids = (1 to 4_000).map(index => s"other-$index") :+ "task-loose"
    val oneOf: RowFilter[Task] = task => ids.map(id => task.id.value == id).reduce(_ || _)
    val noneOf: RowFilter[Task] = task => ids.map(id => task.id.value != id).reduceRight(_ && _)
    val (loose, others) = rows.partition(_.id.value == "task-loose")
    assertEquals(selected(connection, oneOf), loose.map(_.id.value))
    assertEquals(rows.filter(RowFilter.condition(oneOf).isMet), loose)
    assertEquals(selected(connection, noneOf).toSet, others.map(_.id.value).toSet)
    assertEquals(rows.filter(RowFilter.condition(noneOf).isMet), others)

  test("a filter of another entity does not compile"):
    val errors = typeCheckErrors("RowFilter.condition[Task]((_.isActive): RowFilter[User])")
    assertEquals(errors.size, 1, errors.map(_.message))
    assert(errors.head.message.contains("marcel.entity.User"), errors.head.message)

  database.test("an equality test uses the index of its field"): connection =>
    val query =
      RowQuery.select(
        EntityTable(task, Nil, None),
        RowFilter.condition[Task](_.ownerId.contains(owner))
      )
    val plan = Using.resource(connection.prepareStatement(s"EXPLAIN QUERY PLAN ${query.sql}")):
      statement =>
        statement.setString(1, owner.value)
        Using.resource(statement.executeQuery())(_.getString("detail"))
    assert(plan.contains("USING INDEX entity_task.ownerId"), plan)

object RowQuerySpec:
  private val noon = Instant.parse("2026-12-26T12:00:00Z")
  private val firstDate = LocalDate.of(0, 1, 1)
  private val lastDate = LocalDate.of(9999, 12, 31)

  private def minutes(count: Int): PositiveDuration =
    PositiveDuration.ofMinutes(count).fold(failure => sys.error(failure.code), identity)

  // As decimal text it reads back as a Long 96 above the Double.
  private val largeRatio = 4611686018427387904.0

  enum Status derives EnumCodec:
    case Open, Closed, Blocked

  final case class Task(
      id: RefTo[Task],
      createdAt: Instant,
      updatedAt: Instant,
      title: String,
      status: Status,
      priority: Int,
      points: Long,
      ratio: Double,
      isDone: Boolean,
      dueOn: LocalDate,
      opensAt: LocalTime,
      quantity: PositiveInt,
      price: MoneyCents["USD"],
      ownerId: Option[RefTo[User]],
      remindAt: Option[Instant],
      email: Option[Email],
      estimate: Option[Int],
      isPinned: Option[Boolean],
      score: Option[Double],
      length: PositiveDuration,
      pause: Option[PositiveDuration],
      month: YearMonth,
      week: YearWeek,
      nickname: Option[String]
  ) extends Entity[Task] derives MarcelCodec, MarcelEntity:
    def owner(using db: TypedDb[Any]): Option[User] = ownerId.flatMap(_.resolve)
