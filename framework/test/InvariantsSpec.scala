package marcel.test

import io.circe.{Decoder, Encoder, Json}

import java.time.{Instant, LocalDate}
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.i18n.{Message, Messages}
import marcel.policy.*
import marcel.read.*
import marcel.rules.*
import marcel.values.*
import marcel.write.*
import munit.FunSuite
import IntervalTestSupport.built

class InvariantsSpec extends FunSuite:

  case class Wedding(
      id: RefTo[Wedding],
      createdAt: Instant,
      updatedAt: Instant,
      name: String,
      maxGuests: Long
  ) extends Entity[Wedding] derives MarcelCodec, MarcelEntity

  case class Table(
      id: RefTo[Table],
      createdAt: Instant,
      updatedAt: Instant,
      weddingId: RefTo[Wedding],
      capacity: Int
  ) extends Entity[Table] derives MarcelCodec, MarcelEntity:
    def wedding(using db: TypedDb[Any]): Option[Wedding] = weddingId.resolve

  case class Guest(
      id: RefTo[Guest],
      createdAt: Instant,
      updatedAt: Instant,
      weddingId: RefTo[Wedding],
      tableId: Option[RefTo[Table]],
      rsvp: String
  ) extends Entity[Guest] derives MarcelCodec, MarcelEntity:
    def wedding(using db: TypedDb[Any]): Option[Wedding] = weddingId.resolve
    def table(using db: TypedDb[Any]): Option[Table] = tableId.flatMap(_.resolve)

  case class Booking(
      id: RefTo[Booking],
      createdAt: Instant,
      updatedAt: Instant,
      roomId: String,
      period: DateTimeInterval
  ) extends Entity[Booking] derives MarcelCodec, MarcelEntity

  case class Stay(
      id: RefTo[Stay],
      createdAt: Instant,
      updatedAt: Instant,
      roomId: String,
      nights: DateInterval.Inclusive
  ) extends Entity[Stay] derives MarcelCodec, MarcelEntity

  case class Project(
      id: RefTo[Project],
      createdAt: Instant,
      updatedAt: Instant,
      startAt: Instant
  ) extends Entity[Project] derives MarcelCodec, MarcelEntity

  case class Task(
      id: RefTo[Task],
      createdAt: Instant,
      updatedAt: Instant,
      projectId: RefTo[Project],
      dueAt: Option[Instant]
  ) extends Entity[Task] derives MarcelCodec, MarcelEntity:
    def project(using db: TypedDb[Any]): Option[Project] = projectId.resolve

  case class Item(
      id: RefTo[Item],
      createdAt: Instant,
      updatedAt: Instant,
      stock: Long
  ) extends Entity[Item] derives MarcelCodec, MarcelEntity

  case class Allocation(
      id: RefTo[Allocation],
      createdAt: Instant,
      updatedAt: Instant,
      itemId: RefTo[Item],
      qty: Long
  ) extends Entity[Allocation] derives MarcelCodec, MarcelEntity:
    def item(using db: TypedDb[Any]): Option[Item] = itemId.resolve

  private val defs: Map[EntityName, EntityDef[?]] =
    List(
      summon[EntityDef[Wedding]],
      summon[EntityDef[Table]],
      summon[EntityDef[Guest]],
      summon[EntityDef[Booking]],
      summon[EntityDef[Stay]],
      summon[EntityDef[Project]],
      summon[EntityDef[Task]],
      summon[EntityDef[Item]],
      summon[EntityDef[Allocation]]
    ).map(ed => ed.name -> ed).toMap

  private val tableCapacity =
    Invariant
      .count[Guest](_.tableId)
      .where(_.rsvp == "Confirmed")
      .atMost((t, _) => t.capacity.toLong)

  private val weddingMax =
    Invariant.count[Guest](_.weddingId).atMost((w, _) => w.maxGuests)

  private val guestTableSameWedding =
    Invariant.sameParent[Guest, Table, Wedding](
      _.tableId,
      via = _.weddingId,
      mustEqual = _.weddingId
    )

  private val noDoubleBooking =
    Invariant
      .noOverlap[Booking](_.roomId)
      .range(_.period)

  private val noDoubleStay = Invariant.noOverlap[Stay](_.roomId).range(_.nights)

  private val dueAfterStart =
    Invariant
      .row[Task](app.Copy.dueAfterProjectStart)((t, db) =>
        t.dueAt.forall(d => db.view[Project].find(t.projectId).forall(p => d.isAfter(p.startAt)))
      )
      .dependsOn(_.projectId)

  private val stockNotOversold =
    Invariant
      .sum[Allocation](groupBy = _.itemId, of = _.qty)
      .atMost((item, _) => item.stock)

  private val set = Invariants.unsafe(
    tableCapacity,
    weddingMax,
    guestTableSameWedding,
    noDoubleBooking,
    noDoubleStay,
    dueAfterStart,
    stockNotOversold
  )

  private var seq = 0
  private def env(): EventEnvelope =
    seq += 1
    EventEnvelope(EventId(s"e$seq"), Instant.EPOCH, TxnId("txn"), None)

  private def raw[A](a: A)(using ed: EntityDef[A]): Map[String, Json] =
    ed.encoder(a).asObject.map(_.toMap).getOrElse(Map.empty)

  private def createdEv[A <: Entity[A]](a: A)(using ed: EntityDef[A]): Event =
    // Real EntityCreated payloads don't carry framework fields — projection injects them from the
    // ref/envelope. Stripping keeps the chokepoint tests honest with structural validation.
    Event.EntityCreated(
      env(),
      ed.name,
      a.id.toRef,
      raw(a) -- List("id", "createdAt", "updatedAt"),
      Version(1)
    )

  private def updatedEv[A <: Entity[A]](a: A, patch: (String, Json)*)(using
      ed: EntityDef[A]
  ): Event =
    Event.FieldUpdated(env(), ed.name, a.id.toRef, patch.toMap, Version(1), None)

  private def deletedEv[A <: Entity[A]](a: A)(using ed: EntityDef[A]): Event =
    Event.EntityDeleted(env(), ed.name, a.id.toRef, Version(1))

  private def stateOf(events: Event*): RawDb =
    events.foldLeft(Map.empty: RawDb)(Projection.applyEvent(_, _, defs))

  private def validate(state: RawDb, events: Event*): Either[OperationError, Unit] =
    Invariants.validate(set, defs, TypedDb.detached(state), events.toList)

  private def assertViolation(r: Either[OperationError, Unit], clue: String = ""): OperationError =
    r match
      case Left(err) =>
        assertEquals(OperationError.code(err), "INVARIANT_VIOLATION", clue)
        err
      case Right(()) => fail(s"expected INVARIANT_VIOLATION, got pass. $clue")

  private def wedding(id: String, maxGuests: Long = 100): Wedding =
    Wedding(RefTo(id), Instant.EPOCH, Instant.EPOCH, "W", maxGuests)
  private def table(id: String, w: Wedding, capacity: Int): Table =
    Table(RefTo(id), Instant.EPOCH, Instant.EPOCH, w.id, capacity)
  private def guest(
      id: String,
      w: Wedding,
      t: Option[Table],
      rsvp: String = "Confirmed"
  ): Guest =
    Guest(RefTo(id), Instant.EPOCH, Instant.EPOCH, w.id, t.map(_.id), rsvp)

  private val w1 = wedding("w1")
  private val t1 = table("t1", w1, capacity = 2)
  private val t2 = table("t2", w1, capacity = 2)
  private val g1 = guest("g1", w1, Some(t1))
  private val g2 = guest("g2", w1, Some(t1))

  private val fullTableState =
    stateOf(createdEv(w1), createdEv(t1), createdEv(t2), createdEv(g1), createdEv(g2))

  // count + where (table capacity)

  test("count atMost: seating a guest at a full table is rejected"):
    val g3 = guest("g3", w1, Some(t1))
    assertViolation(validate(fullTableState, createdEv(g3)))

  test("the generated violation message renders in both languages"):
    // Only the entity names are the app's own identifiers (`guest`, and the parent `table`) — they
    // ride the message as arguments and stay as declared. Every framework-owned word, the bound
    // ("at most") included, is part of the catalog template and turns into Portuguese with it.
    val g3 = guest("g3", w1, Some(t1))
    val err = assertViolation(validate(fullTableState, createdEv(g3)))
    FrameworkCatalog.assertRenders(
      OperationError.message(err),
      "guest: at most 2 per table (found 3)",
      "guest: no máximo 2 por table (encontrou 3)"
    )

  test("an atLeast violation renders its own bound wording in both languages"):
    // The other bound shape is a DIFFERENT catalog template, not the same sentence with a word
    // swapped in — which is the whole point of selecting on the bound.
    val atLeastTwoTables = Invariant.count[Table](_.weddingId).atLeast(2)
    val s2 = Invariants.unsafe(atLeastTwoTables)
    val state = stateOf(createdEv(w1), createdEv(t1), createdEv(t2))
    Invariants.validate(s2, defs, TypedDb.detached(state), List(deletedEv(t2))) match
      case Left(err) =>
        FrameworkCatalog.assertRenders(
          OperationError.message(err),
          "table: at least 2 per wedding (found 1)",
          "table: no mínimo 2 por wedding (encontrou 1)"
        )
      case Right(()) => fail("expected an atLeast violation")

  test("a value-keyed group renders its own sentence in both languages"):
    val oneBookingPerRoom = Invariant.count[Booking](_.roomId).atMost(1)
    val s2 = Invariants.unsafe(oneBookingPerRoom)
    val state = stateOf(createdEv(booking("b1", "room-a", 100, 200)))
    Invariants.validate(
      s2,
      defs,
      TypedDb.detached(state),
      List(createdEv(booking("b2", "room-a", 300, 400)))
    ) match
      case Left(err) =>
        FrameworkCatalog.assertRenders(
          OperationError.message(err),
          "booking: at most 1 per group (found 2)",
          "booking: no máximo 1 por grupo (encontrou 2)"
        )
      case Right(()) => fail("expected an atMost violation on the value-keyed group")

  test("an atLeast violation on a value-keyed group renders its own sentence"):
    val twoBookingsPerRoom = Invariant.count[Booking](_.roomId).atLeast(2)
    val s2 = Invariants.unsafe(twoBookingsPerRoom)
    val b1 = booking("b1", "room-a", 100, 200)
    val b2 = booking("b2", "room-a", 300, 400)
    val state = stateOf(createdEv(b1), createdEv(b2))
    Invariants.validate(s2, defs, TypedDb.detached(state), List(deletedEv(b2))) match
      case Left(err) =>
        FrameworkCatalog.assertRenders(
          OperationError.message(err),
          "booking: at least 2 per group (found 1)",
          "booking: no mínimo 2 por grupo (encontrou 1)"
        )
      case Right(()) => fail("expected an atLeast violation on the value-keyed group")

  test("a value-keyed violation persisted with a translated group argument still renders"):
    val persisted =
      """{"kind":"text","source":"{entity}: at most {limit} per {group} (found {measured})",
        |"args":{"entity":{"kind":"text","value":"booking"},"limit":{"kind":"number","value":1},
        |"group":{"kind":"translated","value":"group"},
        |"measured":{"kind":"number","value":2}}}""".stripMargin
    io.circe.parser.decode[marcel.i18n.Message](persisted) match
      case Right(message) =>
        FrameworkCatalog.assertRenders(
          message,
          "booking: at most 1 per group (found 2)",
          "booking: no máximo 1 por grupo (encontrou 2)"
        )
      case Left(error) => fail(s"persisted invariant message does not decode: $error")

  test("count atMost: dynamic bound reads the hydrated parent (capacity 2 vs 3)"):
    val bigTable = table("t9", w1, capacity = 3)
    val st = stateOf(
      createdEv(w1),
      createdEv(bigTable),
      createdEv(guest("g1", w1, Some(bigTable))),
      createdEv(guest("g2", w1, Some(bigTable)))
    )
    assertEquals(validate(st, createdEv(guest("g3", w1, Some(bigTable)))), Right(()))

  test("count where: a Declined guest does not count against capacity"):
    val g3 = guest("g3", w1, Some(t1), rsvp = "Declined")
    assertEquals(validate(fullTableState, createdEv(g3)), Right(()))

  test("count: unseated guests (None group key) never participate"):
    val g3 = guest("g3", w1, None)
    assertEquals(validate(fullTableState, createdEv(g3)), Right(()))

  test("count: moving a guest from a full table to one with space passes (post-batch)"):
    assertEquals(
      validate(fullTableState, updatedEv(g2, "tableId" -> Json.fromString("t2"))),
      Right(())
    )

  test("count: moving a guest INTO a full table is rejected"):
    val g3 = guest("g3", w1, Some(t2))
    val st = stateOf(
      createdEv(w1),
      createdEv(t1),
      createdEv(t2),
      createdEv(g1),
      createdEv(g2),
      createdEv(g3)
    )
    assertViolation(validate(st, updatedEv(g3, "tableId" -> Json.fromString("t1"))))

  test("count: delete + create in one batch nets out (delete frees capacity)"):
    val g3 = guest("g3", w1, Some(t1))
    assertEquals(validate(fullTableState, deletedEv(g1), createdEv(g3)), Right(()))

  test("count: editing the parent's capacity below the current count is rejected (parent trigger)"):
    assertViolation(
      validate(fullTableState, updatedEv(t1, "capacity" -> Json.fromInt(1))),
      "lowering capacity under existing seated guests must re-check the group"
    )

  test("count: deleting the parent table together with its guests passes"):
    assertEquals(
      validate(fullTableState, deletedEv(g1), deletedEv(g2), deletedEv(t1)),
      Right(())
    )

  test("count atMost on a second invariant of the same entity (wedding max)"):
    val tiny = wedding("w9", maxGuests = 2)
    val st = stateOf(
      createdEv(tiny),
      createdEv(guest("ga", tiny, None)),
      createdEv(guest("gb", tiny, None))
    )
    assertViolation(validate(st, createdEv(guest("gc", tiny, None))))

  test("message override replaces the generated message"):
    val withMsg = tableCapacity.message(app.Copy.tableIsFull)
    val s2 = Invariants.unsafe(withMsg)
    val g3 = guest("g3", w1, Some(t1))
    Invariants.validate(s2, defs, TypedDb.detached(fullTableState), List(createdEv(g3))) match
      case Left(err) => assertEquals(OperationError.sourceText(err), "Table is full")
      case Right(()) => fail("expected violation")

  private def holdsUpTo(group: String, violation: AggregateViolation[?]): Message =
    Message(
      app.Copy.tableHoldsUpTo,
      "table" -> group,
      "limit" -> violation.limit,
      "count" -> violation.measured
    )

  private val seatedWithValues =
    tableCapacity.message(violation => holdsUpTo(violation.group.id.value, violation))

  private def assertMessage(invariant: InvariantEntry[?], state: RawDb, event: Event)(
      expected: String
  )(using munit.Location): Unit =
    val invariants = Invariants.unsafe(invariant)
    val refusals = List(
      Invariants.validate(invariants, defs, TypedDb.detached(state), List(event)),
      Invariants.validateState(
        invariants,
        TypedDb.detached(Projection.applyEvent(state, event, defs))
      )
    )
    refusals.foreach { refusal =>
      assertEquals(
        Messages.source(OperationError.message(assertViolation(refusal))),
        expected
      )
    }

  private val thirdGuest = createdEv(guest("g3", w1, Some(t1)))

  test("a count's message carries the parent row, the limit and the refused count"):
    assertMessage(seatedWithValues, fullTableState, thirdGuest)(
      "t1 seats 2, and this would make 3"
    )

  test("a message with values goes before or after the re-check triggers"):
    val triggersLast = seatedWithValues.dependsOn(_.weddingId).dependsOnAll[Item]
    val triggersFirst = tableCapacity
      .dependsOn(_.weddingId)
      .dependsOnOptional(_.tableId)
      .dependsOnAll[Item]
      .message(violation => holdsUpTo(violation.group.id.value, violation))
    List(triggersLast, triggersFirst).foreach(
      assertMessage(_, fullTableState, thirdGuest)("t1 seats 2, and this would make 3")
    )
    assertEquals(
      triggersFirst.invariants.map(inv => (inv.rowDeps.size, inv.recheckAllOn.size)),
      List((2, 1))
    )

  test("the last message of an invariant wins, fixed or with values"):
    val fixedLast = seatedWithValues.message(app.Copy.tableIsFull)
    assertMessage(fixedLast, fullTableState, thirdGuest)("Table is full")
    val valuesLast =
      fixedLast.message(violation => Message(app.Copy.atMost, "max" -> violation.limit))
    assertMessage(valuesLast, fullTableState, thirdGuest)("At most 2")

  test("a sum's message measures the sum"):
    val item = Item(RefTo("i1"), Instant.EPOCH, Instant.EPOCH, stock = 10)
    def allocation(id: String, qty: Long) =
      createdEv(Allocation(RefTo(id), Instant.EPOCH, Instant.EPOCH, item.id, qty))
    val oversold =
      stockNotOversold.message(violation => holdsUpTo(violation.group.id.value, violation))
    assertMessage(oversold, stateOf(createdEv(item), allocation("a1", 7)), allocation("a2", 4))(
      "i1 seats 10, and this would make 11"
    )

  test("the message of a value-keyed group carries the key, also under a constant limit"):
    val oneBookingPerRoom = Invariant
      .count[Booking](_.roomId)
      .atMost(1)
      .message(violation => holdsUpTo(violation.group, violation))
    assertMessage(
      oneBookingPerRoom,
      stateOf(createdEv(booking("b1", "room-a", 100, 200))),
      createdEv(booking("b2", "room-a", 300, 400))
    )("room-a seats 1, and this would make 2")

  test("an atLeast message measures zero for a group that lost its last row"):
    val atLeastOneTable = Invariant
      .count[Table](_.weddingId)
      .atLeast(1)
      .message(violation => holdsUpTo(violation.group.name, violation))
    assertMessage(atLeastOneTable, stateOf(createdEv(w1), createdEv(t1)), deletedEv(t1))(
      "W seats 1, and this would make 0"
    )

  test("a value key that does not decode still refuses, with the generated message"):
    case class RoomCode(value: String)
    given Encoder[RoomCode] = Encoder.encodeString.contramap(_.value)
    given Decoder[RoomCode] = Decoder.failedWithMessage("unreadable")
    val oneBookingPerRoom = Invariant
      .count[Booking](booking => RoomCode(booking.roomId))
      .atMost(1)
      .message(violation => holdsUpTo(violation.group.value, violation))
    assertMessage(
      oneBookingPerRoom,
      stateOf(createdEv(booking("b1", "room-a", 100, 200))),
      createdEv(booking("b2", "room-a", 300, 400))
    )("booking: at most 1 per group (found 2)")

  test("a message that throws refuses the write until a fixed one replaces it"):
    val careless = tableCapacity.message(violation =>
      if violation.limit < 9 then throw IllegalStateException("no words")
      else Message(app.Copy.tableIsFull)
    )
    def codeOf(event: Event) = Invariants
      .validate(Invariants.unsafe(careless), defs, TypedDb.detached(fullTableState), List(event))
      .left
      .map(OperationError.code)
    assertEquals(codeOf(thirdGuest), Left("INVARIANT_THREW"))
    assertEquals(codeOf(createdEv(guest("g3", w1, Some(t2)))), Right(()))
    assertMessage(careless.message(app.Copy.tableIsFull), fullTableState, thirdGuest)(
      "Table is full"
    )

  test("a violation has only the fields of its own group"):
    assert(
      scala.compiletime.testing.typeChecks(
        "tableCapacity.message(violation => Message(app.Copy.atMost, \"max\" -> violation.group.capacity))"
      )
    )
    assert(
      !scala.compiletime.testing.typeChecks(
        "tableCapacity.message(violation => Message(app.Copy.atMost, \"max\" -> violation.group.stock))"
      )
    )

  // atLeast

  test("count atLeast: deleting the last row of a group is rejected"):
    val atLeastOneTable = Invariant.count[Table](_.weddingId).atLeast(1)
    val s2 = Invariants.unsafe(atLeastOneTable)
    val st = stateOf(createdEv(w1), createdEv(t1))
    assertViolation(Invariants.validate(s2, defs, TypedDb.detached(st), List(deletedEv(t1))))

  test("count atLeast: deleting the parent together with the last row passes"):
    val atLeastOneTable = Invariant.count[Table](_.weddingId).atLeast(1)
    val s2 = Invariants.unsafe(atLeastOneTable)
    val st = stateOf(createdEv(w1), createdEv(t1))
    assertEquals(
      Invariants.validate(s2, defs, TypedDb.detached(st), List(deletedEv(t1), deletedEv(w1))),
      Right(())
    )

  // sum

  test("sum atMost: overselling stock is rejected"):
    val item = Item(RefTo("i1"), Instant.EPOCH, Instant.EPOCH, stock = 10)
    val a1 = Allocation(RefTo("a1"), Instant.EPOCH, Instant.EPOCH, item.id, qty = 7)
    val st = stateOf(createdEv(item), createdEv(a1))
    val a2 = Allocation(RefTo("a2"), Instant.EPOCH, Instant.EPOCH, item.id, qty = 4)
    val _ = assertViolation(validate(st, createdEv(a2)))
    val a3 = Allocation(RefTo("a3"), Instant.EPOCH, Instant.EPOCH, item.id, qty = 3)
    assertEquals(validate(st, createdEv(a3)), Right(()))

  // sameParent (diamond ref-coherence)

  test("sameParent: seating a guest at another wedding's table is rejected"):
    val w2 = wedding("w2")
    val foreignTable = table("tf", w2, capacity = 10)
    val st = stateOf(createdEv(w1), createdEv(w2), createdEv(foreignTable))
    val g = guest("g9", w1, Some(foreignTable))
    assertViolation(validate(st, createdEv(g)))

  test("sameParent: re-parenting the TABLE under guests is rejected (declared dep)"):
    val w2 = wedding("w2")
    val st = stateOf(createdEv(w1), createdEv(w2), createdEv(t1), createdEv(g1))
    assertViolation(
      validate(st, updatedEv(t1, "weddingId" -> Json.fromString("w2"))),
      "moving the table to another wedding must re-check its guests"
    )

  // noOverlap

  private def booking(id: String, room: String, start: Long, end: Long): Booking =
    Booking(
      RefTo(id),
      Instant.EPOCH,
      Instant.EPOCH,
      room,
      built(DateTimeInterval.exclusive(Instant.ofEpochMilli(start), Instant.ofEpochMilli(end)))
    )

  private def stay(id: String, first: Int, last: Int): Stay =
    Stay(
      RefTo(id),
      Instant.EPOCH,
      Instant.EPOCH,
      "room-a",
      built(DateInterval.Inclusive.of(day(first), day(last)))
    )

  private def day(dayOfMonth: Int): LocalDate = LocalDate.of(2026, 11, dayOfMonth)

  test("noOverlap: overlapping ranges in the same room are rejected"):
    val st = stateOf(createdEv(booking("b1", "room-a", 100, 200)))
    assertViolation(validate(st, createdEv(booking("b2", "room-a", 150, 250))))

  test("noOverlap: the violation names the entity in both languages"):
    val st = stateOf(createdEv(booking("b1", "room-a", 100, 200)))
    val err = assertViolation(validate(st, createdEv(booking("b2", "room-a", 150, 250))))
    FrameworkCatalog.assertRenders(
      OperationError.message(err),
      "booking: overlapping ranges",
      "booking: intervalos sobrepostos"
    )

  test("noOverlap: the detail names the clashing ranges in epoch millis"):
    val st = stateOf(createdEv(booking("b1", "room-a", 100, 200)))
    val err = assertViolation(validate(st, createdEv(booking("b2", "room-a", 150, 250))))
    assertEquals(
      OperationError.detail(err),
      Some("""entity=booking key="room-a" kind=noOverlap ranges=[100,200) and [150,...)""")
    )

  test("noOverlap: touching endpoints do not overlap (half-open ranges)"):
    val st = stateOf(createdEv(booking("b1", "room-a", 100, 200)))
    assertEquals(validate(st, createdEv(booking("b2", "room-a", 200, 300))), Right(()))

  test("noOverlap: same range in a different room passes (value-keyed group)"):
    val st = stateOf(createdEv(booking("b1", "room-a", 100, 200)))
    assertEquals(validate(st, createdEv(booking("b2", "room-b", 100, 200))), Right(()))

  test("noOverlap: date intervals sharing a day overlap, consecutive ones do not"):
    val st = stateOf(createdEv(stay("s1", 1, 3)))
    val _ = assertViolation(validate(st, createdEv(stay("s2", 3, 5))))
    assertEquals(validate(st, createdEv(stay("s3", 4, 5))), Right(()))

  // row + dependsOn

  test("row: a task due before the project start is rejected"):
    val p = Project(RefTo("p1"), Instant.EPOCH, Instant.EPOCH, startAt = Instant.ofEpochMilli(1000))
    val st = stateOf(createdEv(p))
    val bad =
      Task(RefTo("k1"), Instant.EPOCH, Instant.EPOCH, p.id, dueAt = Some(Instant.ofEpochMilli(500)))
    val _ = assertViolation(validate(st, createdEv(bad)))
    val ok = Task(
      RefTo("k2"),
      Instant.EPOCH,
      Instant.EPOCH,
      p.id,
      dueAt = Some(Instant.ofEpochMilli(2000))
    )
    assertEquals(validate(st, createdEv(ok)), Right(()))

  test("row dependsOn: moving the project start past an existing due date is rejected"):
    val p = Project(RefTo("p1"), Instant.EPOCH, Instant.EPOCH, startAt = Instant.ofEpochMilli(1000))
    val k = Task(
      RefTo("k1"),
      Instant.EPOCH,
      Instant.EPOCH,
      p.id,
      dueAt = Some(Instant.ofEpochMilli(2000))
    )
    val st = stateOf(createdEv(p), createdEv(k))
    assertViolation(
      validate(st, updatedEv(p, "startAt" -> Json.fromLong(5000))),
      "changing the referenced project must re-check its tasks"
    )

  // validateState (boot backstop)

  test("validateState: a violating projected state is flagged"):
    val g3 = guest("g3", w1, Some(t1))
    val violating = stateOf(
      createdEv(w1),
      createdEv(t1),
      createdEv(g1),
      createdEv(g2),
      createdEv(g3)
    )
    Invariants.validateState(set, TypedDb.detached(violating)) match
      case Left(err) => assertEquals(OperationError.code(err), "INVARIANT_VIOLATION")
      case Right(()) => fail("expected the boot backstop to flag the over-capacity table")

  test("validateState: a clean state passes"):
    assertEquals(Invariants.validateState(set, TypedDb.detached(fullTableState)), Right(()))

  test("validateState: atLeast flags a live parent with ZERO member rows (empty group)"):
    val atLeastOneTable = Invariant.count[Table](_.weddingId).atLeast(1)
    val s2 = Invariants.unsafe(atLeastOneTable)
    val parentOnly = stateOf(createdEv(w1))
    Invariants.validateState(s2, TypedDb.detached(parentOnly)) match
      case Left(err) => assertEquals(OperationError.code(err), "INVARIANT_VIOLATION")
      case Right(()) => fail("a wedding with zero tables must violate atLeast(1) at boot")

  test("dependsOn and sameParent know the one field their refs come from"):
    def fields(entry: InvariantEntry[?]) = entry.invariants.flatMap(_.rowDeps).map(_.field)
    val always = Invariant.row[Task](app.Copy.boom)((_, _) => true)
    assertEquals(fields(dueAfterStart), List(Some("projectId")))
    assertEquals(fields(guestTableSameWedding), List(Some("tableId")))
    assertEquals(fields(always.dependsOn(task => task.projectId)), List(Some("projectId")))
    assertEquals(fields(always.dependsOn(task => RefTo[Project](task.id.value))), List(None))
    assertEquals(
      fields(always.dependsOnOptional(task => Option.when(task.dueAt.isEmpty)(task.projectId))),
      List(None)
    )

  // app closures that throw

  test("a throwing invariant check becomes INVARIANT_THREW, not an exception"):
    val throwing = Invariant.row[Guest](app.Copy.boom)((_, db) =>
      db.view[Table].all.head.capacity > 0 // .head on no tables: the classic agent .get/.head slip
    )
    val s2 = Invariants.unsafe(throwing)
    val st = stateOf(createdEv(w1))
    val g = guest("g1", w1, None)
    Invariants.validate(s2, defs, TypedDb.detached(st), List(createdEv(g))) match
      case Left(err) =>
        assertEquals(OperationError.code(err), "INVARIANT_THREW")
        // What the caller is told says nothing about the throw — that lives in `detail`.
        FrameworkCatalog.assertRenders(
          OperationError.message(err),
          "An invariant check failed to run.",
          "Uma verificação de invariante falhou ao executar."
        )
      case Right(()) => fail("expected the throw to surface as a deterministic rejection")

  test("an invariant refuses with its own code, and the others keep INVARIANT_VIOLATION"):
    val full = stateOf(createdEv(w1), createdEv(t1), createdEv(g1), createdEv(g2))
    val extra = createdEv(guest("g3", w1, Some(t1)))
    def codeOf(entry: InvariantEntry[?]) =
      val set = Invariants.unsafe(entry)
      val written = Invariants.validate(set, defs, TypedDb.detached(full), List(extra))
      val stored =
        Invariants.validateState(
          set,
          TypedDb.detached(
            stateOf(createdEv(w1), createdEv(t1), createdEv(g1), createdEv(g2), extra)
          )
        )
      assertEquals(written.left.map(OperationError.code), stored.left.map(OperationError.code))
      written.left.map(OperationError.code)
    assertEquals(codeOf(tableCapacity), Left("INVARIANT_VIOLATION"))
    assertEquals(codeOf(tableCapacity.code("TABLE_FULL")), Left("TABLE_FULL"))
    assertEquals(
      codeOf(tableCapacity.code("TABLE_FULL").message(app.Copy.boom)),
      Left("TABLE_FULL")
    )
    assertEquals(
      codeOf(tableCapacity.message(app.Copy.boom).code("TABLE_FULL")),
      Left("TABLE_FULL")
    )

  // InvariantSet construction rules

  test("Invariant.none mixed with real invariants for the same entity fails loudly"):
    intercept[IllegalArgumentException] {
      Invariants.unsafe(Invariant.none[Guest], tableCapacity)
    }

  test("multiple real invariants for the same entity are fine"):
    Invariants.unsafe(tableCapacity, weddingMax)

  // chokepoint: WriteValidation.validateAll runs invariants after structure + uniqueness

  test("WriteValidation.validateAll rejects an invariant violation"):
    val g3 = guest("g3", w1, Some(t1))
    WriteValidation.validateAll(
      defs,
      set,
      WriteConstraintSet.empty,
      TypedDb.detached(fullTableState),
      List(createdEv(g3)),
      WriteRowGate.system
    ) match
      case Left(errs) =>
        assertEquals(errs.map(OperationError.code), List("INVARIANT_VIOLATION"))
      case Right(()) => fail("expected the chokepoint to reject the over-capacity seat")

  test("WriteValidation.validateAll with InvariantSet.empty passes the same batch"):
    val g3 = guest("g3", w1, Some(t1))
    assertEquals(
      WriteValidation.validateAll(
        defs,
        InvariantSet.empty,
        WriteConstraintSet.empty,
        TypedDb.detached(fullTableState),
        List(createdEv(g3)),
        WriteRowGate.system
      ),
      Right(())
    )
