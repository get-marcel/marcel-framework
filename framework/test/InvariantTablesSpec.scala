package marcel.test

import marcel.boot.*
import marcel.codec.*
import marcel.core.*
import marcel.effects.{Clock, CommandPortRegistry, Random as RandomPort, ReadEffect}
import marcel.entity.*
import marcel.evolution.Migration
import marcel.policy.ReadPolicy
import marcel.read.{CommittedState, TypedDb}
import marcel.rules.*
import marcel.runtime.*
import marcel.runtime.db.*
import marcel.runtime.store.EventStore
import marcel.server.AppPublicUrl
import marcel.values.*
import marcel.write.Projection

import cats.effect.IO
import io.circe.syntax.*
import io.circe.{Encoder, Json}
import munit.CatsEffectSuite

import java.nio.file.{Files, Path}
import java.sql.DriverManager
import java.time.{Instant, LocalDate}
import scala.util.Using

/** An invariant decides the same over rows in memory, rows in tables, and rows that no table holds
  * yet.
  */
class InvariantTablesSpec extends CatsEffectSuite:
  import InvariantTablesSpec.*

  private val definitions = marcel.entity.Schema.entitiesOf[Schema]
  private val byName: Map[EntityName, EntityDef[?]] =
    definitions.map(definition => definition.name -> definition).toMap

  private def envelope(id: String) =
    EventEnvelope(EventId(id), Instant.EPOCH, TxnId("txn"), None)

  private def created[A <: Entity[A]](value: A)(using definition: EntityDef[A]): Event =
    val row = definition.encoder(value).asObject.fold(Map.empty[String, Json])(_.toMap)
    val payload = row -- List("id", "createdAt", "updatedAt")
    Event.EntityCreated(
      envelope(value.id.value),
      definition.name,
      value.id.toRef,
      payload,
      Version(1)
    )

  private def updated[A <: Entity[A]](value: A, patch: (String, Json)*)(using
      definition: EntityDef[A]
  ): Event =
    val id = envelope(value.id.value)
    Event.FieldUpdated(id, definition.name, value.id.toRef, patch.toMap, Version(1), None)

  private def deleted[A <: Entity[A]](value: A)(using definition: EntityDef[A]): Event =
    Event.EntityDeleted(envelope(value.id.value), definition.name, value.id.toRef, Version(1))

  private type Outcome = Either[OperationError, Unit]

  private val accepted: Either[(String, Option[String]), Unit] = Right(())
  private def refused(detail: String) = Left(("INVARIANT_VIOLATION", Some(detail)))
  private def threw(detail: String) = Left(("INVARIANT_THREW", Some(detail)))

  private def assertOutcome(
      rows: RawDb,
      invariants: InvariantSet,
      expected: Either[(String, Option[String]), Unit]
  )(outcomeOf: TypedDb[Any] => Outcome)(using munit.Location): IO[Unit] =
    val tables = EntityTables.of(
      definitions,
      Nil,
      invariants.groupings,
      Right(BuildFingerprint("test", "libraries"))
    )
    EventStore.open(Files.createTempFile("invariant-tables-", ".db")).use { store =>
      val repo = store.entityTables(tables)
      val entities = StoredEntities(tables, store.tableReads)
      def outcome(rows: RawDb) = IO.blocking(outcomeOf(TypedDb.detached[Any](rows)))
      for
        _ <- fillTables(repo, CommittedState(Map.empty, EventId("0"), None))
        uncommitted <- outcome(
          rows.foldLeft(entities.reopen(Map.empty)) { case (state, (entity, rows)) =>
            state.updated(entity, state(entity) ++ rows)
          }
        )
        _ <- fillTables(repo, CommittedState(rows, EventId("0"), None))
        stored <- outcome(entities.reopen(rows))
        inMemory <- outcome(rows)
      yield
        assertEquals(
          inMemory.left.map(error => (OperationError.code(error), OperationError.detail(error))),
          expected
        )
        assertEquals(stored, inMemory)
        assertEquals(uncommitted, inMemory)
    }

  private def rowsOf(events: Event*): RawDb =
    events.foldLeft(Map.empty: RawDb)(Projection.applyEvent(_, _, byName))

  private def assertWrite(invariant: InvariantEntry[?], rows: RawDb)(batch: Event*)(
      expected: Either[(String, Option[String]), Unit]
  )(using munit.Location): IO[Unit] =
    val invariants = Invariants.unsafe(invariant)
    assertOutcome(rows, invariants, expected)(
      Invariants.validate(invariants, byName, _, batch.toList)
    )

  private def assertBoot(invariant: InvariantEntry[?], rows: RawDb)(
      expected: Either[(String, Option[String]), Unit]
  )(using munit.Location): IO[Unit] =
    val invariants = Invariants.unsafe(invariant)
    assertOutcome(rows, invariants, expected)(Invariants.validateState(invariants, _))

  private val morning = booking("morning", roomA, 0, 10)
  private val evening = booking("evening", roomA, 20, 30)
  private val backwards = booking("backwards", roomB, 10, 5)
  private val rooms = List(created(roomA), created(roomB))
  private val noPeriod = threw("NoSuchElementException: None.get")

  /** Each fails on [[backwards]], but only once it asks what the row gives its room. */
  private val throwingContributions = List(
    noOverlap,
    Invariant.count[Booking](_.roomId).where(_.period.duration.toMillis > 0).atMost(5),
    Invariant.sum[Booking](_.roomId, of = _.period.duration.toMillis).atMost(500)
  )

  test("a row that is invalid only between two events of a batch does not refuse it"):
    throwingContributions.foldLeft(IO.unit)((done, invariant) =>
      done *> assertWrite(invariant, rowsOf((rooms :+ created(morning))*))(
        updated(morning, "start" -> 40.asJson),
        updated(morning, "end" -> 50.asJson)
      )(accepted)
    )

  test("a stored row on which an invariant throws can be repaired and deleted"):
    val rows = rowsOf((rooms ++ List(created(morning), created(backwards)))*)
    throwingContributions.foldLeft(IO.unit)((done, invariant) =>
      done *>
        assertWrite(invariant, rows)(updated(backwards, "end" -> 15.asJson))(accepted) *>
        assertWrite(invariant, rows)(deleted(backwards))(accepted)
    )

  test("a row on which an invariant throws fails the checks of its own group alone"):
    val other = booking("other", roomB, 40, 50)
    val rows = rowsOf((rooms ++ List(created(morning), created(backwards)))*)
    throwingContributions.foldLeft(IO.unit)((done, invariant) =>
      done *>
        assertWrite(invariant, rows)(created(evening))(accepted) *>
        assertWrite(invariant, rows)(created(other))(noPeriod) *>
        assertWrite(invariant, rows)(updated(backwards, "roomId" -> "a".asJson))(noPeriod) *>
        assertWrite(invariant, rowsOf(rooms*))(created(backwards))(noPeriod) *>
        assertBoot(invariant, rows)(noPeriod)
    )

  test("a repair does not hide another row of the group on which the invariant throws"):
    val another = booking("another", roomB, 9, 8)
    assertWrite(
      noOverlap,
      rowsOf((rooms ++ List(created(backwards), created(another)))*)
    )(updated(backwards, "end" -> 15.asJson))(noPeriod)

  test("a group that ended with its parent asks its rows for nothing"):
    val count = throwingContributions(1)
    val rows = rowsOf((rooms :+ created(backwards))*)
    assertWrite(count, rows)(deleted(roomB))(accepted) *>
      assertBoot(count, rowsOf(created(roomA), created(backwards)))(accepted)

  test("a group key that throws refuses a boot that has no live parent"):
    val keyed = Invariant
      .count[Booking](row =>
        if row.end < row.start then throw IllegalArgumentException("backwards") else row.roomId
      )
      .atLeast(2)
    assertBoot(keyed, rowsOf(created(backwards)))(threw("IllegalArgumentException: backwards")) *>
      assertBoot(keyed, rowsOf(created(morning)))(accepted)

  test("a group key that throws fails every check of its invariant"):
    val keyed = Invariant
      .count[Booking](row =>
        if row.end < row.start then throw IllegalArgumentException("backwards") else row.floor
      )
      .atMost(5)
    val rows = rowsOf(created(morning), created(backwards))
    val noKey = threw("IllegalArgumentException: backwards")
    assertWrite(keyed, rows)(created(evening))(noKey) *>
      assertWrite(keyed, rows)(updated(backwards, "end" -> 15.asJson))(noKey) *>
      assertWrite(keyed, rows)(created(roomA))(accepted) *>
      assertBoot(keyed, rows)(noKey) *>
      assertBoot(keyed, rowsOf(created(morning)))(accepted)

  test("a count and a sum go by the rows that the batch leaves"):
    val count =
      Invariant.count[Booking](_.roomId).where(_.guests > 0).atMost((room, _) => room.seats)
    val sum = Invariant.sum[Booking](_.roomId, of = _.guests).atMost((room, _) => room.seats)
    val late = booking("late", roomA, 40, 50)
    val rows = rowsOf((rooms ++ List(created(morning), created(evening)))*)
    def tooMany(kind: String) =
      refused(s"""entity=booking key="a" kind=$kind measured=3 limit=2""")
    List(count -> "count", sum -> "sum").foldLeft(IO.unit) { case (done, (invariant, kind)) =>
      done *>
        assertWrite(invariant, rows)(created(late))(tooMany(kind)) *>
        assertWrite(invariant, rows)(created(late), deleted(morning))(accepted) *>
        assertWrite(invariant, rows)(created(late.copy(guests = 0)))(accepted) *>
        assertWrite(invariant, rows)(created(late.copy(roomId = Some(roomB.id))))(accepted) *>
        assertWrite(invariant, rows)(updated(roomA, "seats" -> 1.asJson))(
          refused(s"""entity=booking key="a" kind=$kind measured=2 limit=1""")
        ) *>
        assertWrite(invariant, rows)(deleted(roomA))(accepted) *>
        assertBoot(invariant, rows)(accepted) *>
        assertBoot(invariant, Projection.applyEvent(rows, created(late), byName))(tooMany(kind))
    }

  test("a lower bound holds for a group that lost its last row, and for a parent without rows"):
    val atLeastOne = Invariant.count[Booking](_.roomId).atLeast(1)
    val empty = refused("""entity=booking key="a" kind=count measured=0 limit=1""")
    val rows = rowsOf(created(roomA), created(morning))
    assertWrite(atLeastOne, rows)(deleted(morning))(empty) *>
      assertWrite(atLeastOne, rows)(deleted(morning), deleted(roomA))(accepted) *>
      assertBoot(atLeastOne, rowsOf(created(roomA)))(empty)

  test("ranges of one group may touch and not overlap"):
    val rows = rowsOf((rooms ++ List(created(morning), created(evening)))*)
    val between = booking("between", roomA, 10, 20)
    val overlap = refused("""entity=booking key="a" kind=noOverlap ranges=[0,10) and [9,...)""")
    assertWrite(noOverlap, rows)(created(between))(accepted) *>
      assertWrite(noOverlap, rows)(created(between.copy(start = 9)))(overlap) *>
      assertWrite(noOverlap, rows)(created(between.copy(roomId = Some(roomB.id), start = 9)))(
        accepted
      ) *>
      assertBoot(noOverlap, rows)(accepted) *>
      assertBoot(noOverlap, Projection.applyEvent(rows, created(between.copy(start = 9)), byName))(
        overlap
      )

  test("a range may end past what epoch milliseconds hold"):
    val stays = Invariant.noOverlap[Stay](_.roomId).range(_.days)
    def stay(id: String, start: LocalDate, end: LocalDate) =
      Stay(
        RefTo(id),
        Instant.EPOCH,
        Instant.EPOCH,
        roomA.id,
        IntervalTestSupport.built(DateInterval.Exclusive.of(start, end))
      )
    val day = LocalDate.of(2026, 12, 1)
    val forever = stay("forever", day, LocalDate.MAX)
    val before = stay("before", day.minusDays(3), day)
    assertWrite(stays, rowsOf(created(forever)))(created(before))(accepted) *>
      assertBoot(stays, rowsOf(created(forever), created(before)))(accepted)

  test("dependsOn checks the rows that point at a changed row"):
    val fits = Invariant
      .row[Booking](app.Copy.boom)((row, db) =>
        row.roomId.flatMap(db.view[Room].find(_)).forall(_.seats >= row.guests)
      )
      .dependsOnOptional(_.roomId)
    val rows = rowsOf((rooms ++ List(created(morning), created(evening.copy(guests = 2))))*)
    val tooSmall = refused("entity=booking ref=evening kind=row")
    assertWrite(fits, rows)(updated(roomA, "seats" -> 1.asJson))(tooSmall) *>
      assertWrite(fits, rows)(updated(roomB, "seats" -> 0.asJson))(accepted) *>
      assertBoot(fits, Projection.applyEvent(rows, updated(roomA, "seats" -> 1.asJson), byName))(
        tooSmall
      )

  test("a dynamic bound of a value group receives the key as a row writes it"):
    def limited(written: String) = Invariant
      .count[Booking](_.floor)
      .atMost((floor, _) => if floor.toString == written then 1L else 5L)
      .dependsOnAll[Room]
    def onFloor(id: String, floor: String) =
      created(booking(id, roomA, 0, 10).copy(floor = BigDecimal(floor)))
    List("1.50", "100", "-20.0").foldLeft(IO.unit) { (done, floor) =>
      val rows = rowsOf(created(roomA), onFloor("one", floor), onFloor("two", floor))
      val tooMany = refused(s"entity=booking key=$floor kind=count measured=2 limit=1")
      done *>
        assertBoot(limited(floor), rows)(tooMany) *>
        assertWrite(limited(floor), rows)(updated(roomA, "seats" -> 1.asJson))(tooMany)
    }

  test("dependsOnAll checks every group, and names it as its rows write it"):
    def onFloor(id: String, floor: String) =
      booking(id, roomA, 0, 10).copy(floor = BigDecimal(floor), spot = Spot("z", 1))
    def limited(count: InvariantEntry[Booking]) = count.dependsOnAll[Room]
    def limit(db: TypedDb[Any]) = db.view[Room].all.map(_.seats).sum
    val byFloor = limited(Invariant.count[Booking](_.floor).atMost((_, db) => limit(db)))
    val bySpot = limited(Invariant.count[Booking](_.spot).atMost((_, db) => limit(db)))
    val overlapping = Invariant.noOverlap[Booking](_.floor).range(_.period)
    def pair(floor: String) =
      rowsOf(created(roomA), created(onFloor("one", floor)), created(onFloor("two", floor)))
    def over(key: String) = refused(s"entity=booking key=$key kind=count measured=2 limit=1")
    val shrunk = updated(roomA, "seats" -> 1.asJson)
    List("100", "1.50", "0", "-2000").foldLeft(IO.unit)((done, floor) =>
      done *>
        assertWrite(byFloor, pair(floor))(shrunk)(over(floor)) *>
        assertBoot(byFloor, Projection.applyEvent(pair(floor), shrunk, byName))(over(floor)) *>
        assertBoot(overlapping, pair(floor))(
          refused(s"entity=booking key=$floor kind=noOverlap ranges=[0,10) and [0,...)")
        )
    ) *>
      assertWrite(bySpot, pair("1"))(shrunk)(over("""{"row":"z","column":1}""")) *>
      assertWrite(byFloor, pair("100"))(updated(roomA, "seats" -> 3.asJson))(accepted)

  private def options(
      log: Path,
      invariant: InvariantEntry[?],
      migrations: List[Migration[?]] = Nil
  ): RuntimeOptions[Unit, Unit, Unit] =
    RuntimeOptions[Unit, Unit, Unit](
      appPublicUrl = AppPublicUrl.forScenarios,
      commandPorts = CommandPortRegistry(()),
      readPolicy = ReadPolicy.denyAll,
      authContextEncoder = Encoder.encodeUnit,
      dbPath = log,
      entities = definitions,
      ports = (),
      migrations = migrations,
      invariants = Invariants.unsafe(invariant)
    )

  private def logOf(events: Event*): IO[Path] =
    IO(Files.createTempFile("invariant-tables-", ".db"))
      .flatTap(EventStore.open(_).use(_.append(events.toList)))

  test("a runtime keeps the groups of a declared invariant in the entity's table"):
    val query = """SELECT "_group_0", "_start_0", "_end_0", "_failed_0" FROM entity_booking"""
    def grouped(log: Path) =
      Using.resource(DriverManager.getConnection(s"jdbc:sqlite:$log"))(connection =>
        Using.resource(connection.createStatement().executeQuery(query))(row =>
          Iterator
            .continually(row)
            .takeWhile(_.next())
            .map(row => (1 to 4).map(row.getString(_)).toList)
            .toList
        )
      )
    for
      log <- logOf(created(roomA), created(morning))
      _ <- Runtime.create(options(log, noOverlap)).use_
      rows <- IO.blocking(grouped(log))
    yield assertEquals(rows, List(List("""["a"]""", "0", "10", null)))

  test("a migration repairs or deletes the rows on which a new invariant throws"):
    def bookings(migrations: List[Migration[?]]) =
      logOf(created(roomB), created(backwards), created(backwards.copy(id = RefTo("again"))))
        .flatMap(log =>
          Runtime
            .create(options(log, noOverlap, migrations))
            .use(_.state.map(_(MarcelEntity.of[Booking].name).keySet.map(_.value)))
        )
    for
      unrepaired <- bookings(Nil).attempt
      repaired <- bookings(List(RepairBookings))
    yield
      assertEquals(
        unrepaired.left.map(_.getMessage.contains("INVARIANT_THREW")),
        Left(true)
      )
      assertEquals(repaired, Set("backwards"))

object InvariantTablesSpec:
  final case class Room(
      id: RefTo[Room],
      createdAt: Instant,
      updatedAt: Instant,
      seats: Long
  ) extends Entity[Room] derives MarcelCodec, MarcelEntity:
    def bookings(using db: TypedDb[Schema]): List[Booking] =
      db.bookings.where(_.roomId.contains(this.id))
    def stays(using db: TypedDb[Schema]): List[Stay] = db.stays.where(_.roomId == this.id)

  final case class Spot(row: String, column: Int) derives MarcelCodec

  final case class Booking(
      id: RefTo[Booking],
      createdAt: Instant,
      updatedAt: Instant,
      roomId: Option[RefTo[Room]],
      floor: BigDecimal,
      spot: Spot,
      start: Long,
      end: Long,
      guests: Long
  ) extends Entity[Booking] derives MarcelCodec, MarcelEntity:
    def room(using db: TypedDb[Schema]): Option[Room] = roomId.flatMap(_.resolve)

    /** Throws for a booking that ends before it starts. */
    def period: DateTimeInterval =
      DateTimeInterval
        .exclusive(Instant.ofEpochMilli(start), Instant.ofEpochMilli(end))
        .toOption
        .get

  final case class Stay(
      id: RefTo[Stay],
      createdAt: Instant,
      updatedAt: Instant,
      roomId: RefTo[Room],
      days: DateInterval.Exclusive
  ) extends Entity[Stay] derives MarcelCodec, MarcelEntity:
    def room(using db: TypedDb[Schema]): Option[Room] = roomId.resolve

  final case class Schema(rooms: Room, bookings: Booking, stays: Stay)

  private val roomA = Room(RefTo("a"), Instant.EPOCH, Instant.EPOCH, seats = 2)
  private val roomB = Room(RefTo("b"), Instant.EPOCH, Instant.EPOCH, seats = 2)

  private def booking(id: String, room: Room, start: Long, end: Long): Booking =
    Booking(
      RefTo(id),
      Instant.EPOCH,
      Instant.EPOCH,
      Some(room.id),
      BigDecimal(1),
      Spot("a", 1),
      start,
      end,
      guests = 1
    )

  private val noOverlap = Invariant.noOverlap[Booking](_.roomId).range(_.period)

  final case class BookingEnd(end: Long) extends PatchShape[Booking] derives PatchSchema

  object RepairBookings extends Migration[Schema]:
    val date = LocalDate.of(2026, 12, 1)
    val slug = "repair_bookings"
    override def run(using
        db: TypedDb[Schema],
        clock: Clock,
        random: RandomPort,
        cap: ReadEffect
    ): List[EventDraft] =
      List(
        EventDraft.updateEntity(Patch.of[BookingEnd](RefTo("backwards")).set(_.end, 15L)),
        EventDraft.deleteEntity[Booking](RefTo("again"))
      )
