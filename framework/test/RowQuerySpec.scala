package marcel.test

import marcel.codec.{EnumCodec, MarcelCodec}
import marcel.core.*
import marcel.entity.*
import marcel.read.{RowFilter, StoredScalar, TypedDb}
import marcel.runtime.store.RowQuery
import marcel.values.{Email, MoneyCents, PositiveDuration, PositiveInt}

import io.circe.Json
import io.circe.syntax.*
import munit.FunSuite

import java.sql.{Connection, DriverManager}
import java.time.{Instant, LocalDate, LocalTime}
import scala.collection.immutable.TreeSet
import scala.compiletime.testing.typeCheckErrors
import scala.util.{Random, Using}

class RowQuerySpec extends FunSuite:
  import RowQuerySpec.*

  private val task = MarcelEntity.of[Task]

  private val rows: List[Task] =
    val random = Random(748)
    def maybe[V](value: => V): Option[V] = Option.when(random.nextInt(3) > 0)(value)
    val tasks = List.tabulate(600) { index =>
      Task(
        id = RefTo[Task](s"task-$index"),
        createdAt = noon.plusSeconds(random.nextInt(5) - 2L),
        updatedAt = noon,
        title = random.shuffle(List("", "a", "A", "é", "it's", "null")).head,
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
        pause = maybe(minutes(1 + random.nextInt(3)))
      )
    }
    val looselyStored = Json.obj(
      "id" -> "task-loose".asJson,
      "opensAt" -> "09:00".asJson,
      "email" -> " Person1@Example.com".asJson
    )
    tasks.head.asJson.deepMerge(looselyStored).as[Task].fold(throw _, _ :: tasks)

  private val database = FunFixture[Connection](
    setup = _ =>
      val connection = DriverManager.getConnection("jdbc:sqlite::memory:")
      val columns = task.fields.keys.toList.sorted
      Using.resource(connection.createStatement()) { statement =>
        statement.execute(
          columns
            .map(name => s""""$name" ${affinity(task.fields(name))}""")
            .mkString("""CREATE TABLE "task" (""", ", ", ")")
        ): Unit
      }
      val placeholders = columns.map(_ => "?").mkString(", ")
      Using.resource(
        connection.prepareStatement(s"""INSERT INTO "task" VALUES ($placeholders)""")
      ) { insert =>
        rows.foreach { row =>
          val stored = row.asJsonObject
          columns.zipWithIndex.foreach { (name, index) =>
            insert.setObject(index + 1, stored(name).fold(null)(stored => sqliteValue(stored)))
          }
          insert.executeUpdate(): Unit
        }
      }
      connection
    ,
    teardown = _.close()
  )

  private def affinity(field: FieldDef): String = field match
    case FieldDef.Num(_, NumberKind.Decimal, _) => "REAL"
    case _: (FieldDef.Num | FieldDef.Bool | FieldDef.DateTime | FieldDef.Money |
          FieldDef.Duration) =>
      "INTEGER"
    case _ => "TEXT"

  private def sqliteValue(value: Json): Any =
    value.fold(
      null,
      flag => if flag then 1 else 0,
      number => number.toLong.getOrElse(number.toDouble),
      identity,
      _ => fail("the fixture stores scalars only"),
      _ => fail("the fixture stores scalars only")
    )

  private def selected(connection: Connection, filter: RowFilter[Task]): List[String] =
    val query = RowQuery.select(task, filter)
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
  private val includesAll = false
  private val ignoringCase = TreeSet("a")(using Ordering.by((text: String) => text.toLowerCase))
  private val noLimit: Option[Int] = None
  private val insideMillisecond = noon.plusNanos(500_000)
  private val people = Set(owner, RefTo[User]("user-2"))

  private val filters: List[(String, RowFilter[Task])] = List(
    "text equality" -> RowFilter.of(_.title == "a"),
    "text with a quote" -> RowFilter.of(_.title == "it's"),
    "empty text" -> RowFilter.of(_.title == ""),
    "text inequality" -> RowFilter.of(_.title != "é"),
    "enum equality" -> RowFilter.of(_.status == Status.Open),
    "enum inequality" -> RowFilter.of(_.status != Status.Open),
    "Int order" -> RowFilter.of(_.priority < limit),
    "Int order, value first" -> RowFilter.of(task => limit <= task.priority),
    "Int against Long" -> RowFilter.of(_.priority > 0L),
    "Long against Int" -> RowFilter.of(_.points >= 1),
    "Long equality" -> RowFilter.of(_.points == 1_000_000_000_000L),
    "Double order" -> RowFilter.of(_.ratio <= -0.5),
    "Double against Int" -> RowFilter.of(_.ratio == 1),
    "Boolean field" -> RowFilter.of(_.isDone),
    "negated Boolean field" -> RowFilter.of(task => !task.isDone),
    "Boolean equality" -> RowFilter.of(_.isDone == false),
    "instant before" -> RowFilter.of(_.createdAt.isBefore(noon)),
    "instant not after" -> RowFilter.of(task => !task.createdAt.isAfter(noon)),
    "instant, value first" -> RowFilter.of(task => noon.isBefore(task.createdAt)),
    "date after" -> RowFilter.of(_.dueOn.isAfter(LocalDate.of(2026, 12, 25))),
    "date equality" -> RowFilter.of(_.dueOn == LocalDate.of(2026, 12, 25)),
    "primitive equality" -> RowFilter.of(_.quantity == PositiveInt.unsafe(2)),
    "primitive value order" -> RowFilter.of(_.quantity.value > 1),
    "money value order" -> RowFilter.of(_.price.value >= 100L),
    "duration equality" -> RowFilter.of(_.length == minutes(2)),
    "duration order" -> RowFilter.of(_.length.millis > minutes(1).millis),
    "optional duration order" -> RowFilter.of(_.pause.exists(_.millis <= 120_000)),
    "sorted set as a list" -> RowFilter.of(task => ignoringCase.toList.contains(task.title)),
    "sorted set as a set" -> RowFilter.of(task => ignoringCase.toSet[String].contains(task.title)),
    "own id" -> RowFilter.of(_.id == RefTo[Task]("task-7")),
    "absent" -> RowFilter.of(_.ownerId.isEmpty),
    "present" -> RowFilter.of(_.ownerId.isDefined),
    "nonEmpty" -> RowFilter.of(_.ownerId.nonEmpty),
    "optional contains" -> RowFilter.of(_.ownerId.contains(owner)),
    "optional not contains" -> RowFilter.of(task => !task.ownerId.contains(owner)),
    "optional equals Some" -> RowFilter.of(_.ownerId == Some(owner)),
    "optional equals an Option" -> RowFilter.of(_.ownerId == someOwner),
    "optional differs from an Option" -> RowFilter.of(_.ownerId != someOwner),
    "optional equals None" -> RowFilter.of(_.ownerId == noOwner),
    "optional email" -> RowFilter.of(_.email.contains(Email.unsafe("person1@example.com"))),
    "exists" -> RowFilter.of(_.remindAt.exists(_.isBefore(noon))),
    "negated exists" -> RowFilter.of(task => !task.remindAt.exists(_.isBefore(noon))),
    "exists over a negation" -> RowFilter.of(_.estimate.exists(hours => !(hours > 1))),
    "exists over a range" -> RowFilter.of(_.estimate.exists(hours => hours > 0 && hours < 3)),
    "exists reading the row" -> RowFilter.of(task => task.estimate.exists(_ > 1 && task.isDone)),
    "exists on a flag" -> RowFilter.of(_.isPinned.exists(pinned => pinned)),
    "forall" -> RowFilter.of(_.estimate.forall(_ > 1)),
    "negated forall" -> RowFilter.of(task => !task.estimate.forall(_ > 1)),
    "set contains" -> RowFilter.of(task => List("a", "é").contains(task.title)),
    "empty set contains" -> RowFilter.of(task => Set.empty[Status].contains(task.status)),
    "option contains the field" -> RowFilter.of(task => Option("A").contains(task.title)),
    "set contains an optional field" ->
      RowFilter.of(task => Set(someOwner, noOwner).contains(task.ownerId)),
    "exists in a set" -> RowFilter.of(_.ownerId.exists(people.contains(_))),
    "constant or a test" -> RowFilter.of(task => includesAll || task.priority == limit),
    "constant and a test" -> RowFilter.of(task => !includesAll && task.priority == limit),
    "only a constant" -> RowFilter.of(_ => includesAll),
    "guarded value, negated guard" ->
      RowFilter.of(task => !noLimit.isDefined || task.priority == noLimit.get),
    "guarded value after a test" ->
      RowFilter.of(task => task.isDone && noLimit.isDefined && task.priority == noLimit.get),
    "guarded value after an alternative" ->
      RowFilter.of(task => task.isDone || noLimit.isEmpty || task.priority == noLimit.get),
    "a test and a constant" -> RowFilter.of(task => task.isDone && !includesAll),
    "a test or a constant" -> RowFilter.of(task => task.isDone || includesAll),
    "date before every later date" -> RowFilter.of(_.dueOn.isBefore(LocalDate.MAX)),
    "date after a date past year 9999" -> RowFilter.of(_.dueOn.isAfter(LocalDate.MAX)),
    "date before a date below year 0" -> RowFilter.of(_.dueOn.isBefore(LocalDate.MIN)),
    "date after every earlier date" -> RowFilter.of(_.dueOn.isAfter(LocalDate.MIN)),
    "date before the last stored date" -> RowFilter.of(_.dueOn.isBefore(lastDate)),
    "date after the first stored date" -> RowFilter.of(_.dueOn.isAfter(firstDate)),
    "date equal to an unstorable date" -> RowFilter.of(_.dueOn == LocalDate.MAX),
    "instant before Instant.MAX" -> RowFilter.of(_.createdAt.isBefore(Instant.MAX)),
    "instant after Instant.MAX" -> RowFilter.of(_.createdAt.isAfter(Instant.MAX)),
    "instant before Instant.MIN" -> RowFilter.of(_.createdAt.isBefore(Instant.MIN)),
    "instant after Instant.MIN" -> RowFilter.of(_.createdAt.isAfter(Instant.MIN)),
    "instant equal to Instant.MAX" -> RowFilter.of(_.createdAt == Instant.MAX),
    "optional instant before Instant.MAX" ->
      RowFilter.of(_.remindAt.exists(_.isBefore(Instant.MAX))),
    "not an optional instant before Instant.MAX" ->
      RowFilter.of(task => !task.remindAt.exists(_.isBefore(Instant.MAX))),
    "instant before a part of a millisecond" ->
      RowFilter.of(_.createdAt.isBefore(insideMillisecond)),
    "instant not before a part of a millisecond" ->
      RowFilter.of(task => !task.createdAt.isBefore(insideMillisecond)),
    "instant after a part of a millisecond" ->
      RowFilter.of(_.createdAt.isAfter(insideMillisecond)),
    "part of a millisecond before an instant" ->
      RowFilter.of(task => insideMillisecond.isBefore(task.createdAt)),
    "instant equal to a part of a millisecond" -> RowFilter.of(_.createdAt == insideMillisecond),
    "instant different from a part of a millisecond" ->
      RowFilter.of(_.createdAt != insideMillisecond),
    "optional instant contains a part of a millisecond" ->
      RowFilter.of(_.remindAt.contains(insideMillisecond)),
    "instants with a part of a millisecond" ->
      RowFilter.of(task => Set(noon, insideMillisecond).contains(task.createdAt)),
    "Double below infinity" -> RowFilter.of(_.ratio < Double.PositiveInfinity),
    "Double above infinity" -> RowFilter.of(_.ratio >= Double.PositiveInfinity),
    "Double above negative infinity" -> RowFilter.of(_.ratio > Double.NegativeInfinity),
    "Double below negative infinity" -> RowFilter.of(_.ratio <= Double.NegativeInfinity),
    "Double equal to infinity" -> RowFilter.of(_.ratio == Double.PositiveInfinity),
    "Double below NaN" -> RowFilter.of(_.ratio < Double.NaN),
    "Double not below NaN" -> RowFilter.of(task => !(task.ratio < Double.NaN)),
    "Double equal to NaN" -> RowFilter.of(_.ratio == Double.NaN),
    "Double different from NaN" -> RowFilter.of(_.ratio != Double.NaN),
    "Double equal to negative zero" -> RowFilter.of(_.ratio == -0.0),
    "large Double equality" -> RowFilter.of(_.ratio == largeRatio),
    "large Double order" -> RowFilter.of(_.ratio >= largeRatio),
    "optional Double contains NaN" -> RowFilter.of(_.score.contains(Double.NaN)),
    "optional Double differs from NaN" -> RowFilter.of(_.score != Some(Double.NaN)),
    "optional Double below infinity" ->
      RowFilter.of(_.score.exists(_ < Double.PositiveInfinity)),
    "optional Double in a list with NaN" ->
      RowFilter.of(task => List(None, Some(Double.NaN), Some(0.5)).contains(task.score)),
    "time equality" -> RowFilter.of(_.opensAt == LocalTime.of(9, 0)),
    "times contain" ->
      RowFilter.of(task => Set(LocalTime.of(8, 0), LocalTime.of(9, 0)).contains(task.opensAt)),
    "nested" -> RowFilter.of(task =>
      !(task.ownerId.contains(owner) || task.isDone && task.priority < limit) &&
        (task.status == Status.Closed || task.email.isEmpty)
    )
  )

  filters.foreach { (name, filter) =>
    database.test(s"the same rows in memory and in SQLite: $name") { connection =>
      assertEquals(
        selected(connection, filter).sorted,
        rows.filter(filter).map(_.id.value).sorted
      )
    }
  }

  test("values reach SQLite as parameters, never as SQL text"):
    val query = RowQuery.select(task, RowFilter.of[Task](_.title == "x' OR 1=1 --"))
    assert(!query.sql.contains("OR 1=1"), query.sql)
    assertEquals(query.parameters, List(StoredScalar.Text("x' OR 1=1 --")))

  test("a filter of another entity does not compile"):
    val errors = typeCheckErrors("RowQuery.select(task, RowFilter.of[User](_.isActive))")
    assertEquals(errors.size, 1, errors.map(_.message))
    assert(errors.head.message.contains("RowFilter[marcel.entity.User]"), errors.head.message)

  database.test("an equality test uses the index of its field"): connection =>
    val query = RowQuery.select(task, RowFilter.of[Task](_.ownerId.contains(owner)))
    Using.resource(connection.createStatement()): statement =>
      statement.execute("""CREATE INDEX "taskOwner" ON "task" ("ownerId")"""): Unit
    val plan = Using.resource(connection.prepareStatement(s"EXPLAIN QUERY PLAN ${query.sql}")):
      statement =>
        statement.setString(1, owner.value)
        Using.resource(statement.executeQuery())(_.getString("detail"))
    assert(plan.contains("USING INDEX taskOwner"), plan)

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
      pause: Option[PositiveDuration]
  ) extends Entity[Task] derives MarcelCodec, MarcelEntity:
    def owner(using db: TypedDb[Any]): Option[User] = ownerId.flatMap(_.resolve)
