package marcel.test

import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.policy.DependencyPath
import marcel.read.*
import marcel.rules.InvariantSet
import marcel.runtime.TrackingDb
import marcel.runtime.db.*
import marcel.runtime.store.EventStore
import marcel.values.DateTimeInterval

import cats.effect.IO
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import munit.CatsEffectSuite

import java.nio.file.Files
import java.sql.{Connection, DriverManager}
import java.time.Instant
import java.util.concurrent.atomic.{AtomicInteger, AtomicReference}
import scala.concurrent.duration.*
import scala.util.{Random, Success, Try, Using}

class TableRowsSpec extends CatsEffectSuite:
  import TableRowsSpec.*

  private val note = MarcelEntity.of[Note]

  private def emailOf(row: EntityInstance): Option[String] =
    row("email").asString.map(email =>
      if email.contains("Person3") then throw IllegalArgumentException("Person3") else email
    )

  private val emailLengths = RowGrouping.Measured(
    note.name,
    row => row.get("text").map(RowMembership(_, emailOf(row).map(_.length.toLong)))
  )

  private val emailPeriods = RowGrouping.Timed(
    note.name,
    row =>
      row
        .get("parentId")
        .filterNot(_.isNull)
        .map(RowMembership(_, emailOf(row).map(email => period(email.hashCode, Int.MaxValue + 1L))))
  )

  private val failsOnOneGroup = RowGrouping.Measured(
    note.name,
    row =>
      if row("text") == "text-2".asJson && row("parentId") == "note-2é".asJson then
        throw IllegalArgumentException("no group")
      else Some(RowMembership(row("parentId"), Some(1)))
  )

  private def period(start: Long, end: Long): DateTimeInterval =
    IntervalTestSupport.built(
      DateTimeInterval.exclusive(Instant.ofEpochMilli(start), Instant.ofEpochMilli(end))
    )

  private val tables = EntityTables.of(
    marcel.entity.Schema.entitiesOf[Schema],
    Nil,
    TestInvariants.grouping(note, emailLengths, emailPeriods, failsOnOneGroup),
    Right(TestBuild("test"))
  )

  private def rowOf(ref: Ref, text: String, email: Option[String], parent: Option[String]) =
    ref -> createdAt(text.length.asJson)(
      Map(
        "id" -> ref.value.asJson,
        "updatedAt" -> 0.asJson,
        EntityRecord.UpdatedAtField -> 0.asJson,
        "text" -> text.asJson,
        "email" -> email.asJson,
        "parentId" -> parent.asJson
      )
    )

  private def createdAt(time: Json)(row: EntityInstance): EntityInstance =
    row ++ List("createdAt", EntityRecord.CreatedAtField).map(_ -> time)

  private def randomRow(random: Random): (Ref, EntityInstance) =
    rowOf(
      Ref(s"note-${random.nextInt(8)}é"),
      s"text-${random.nextInt(3)}",
      Option.when(random.nextBoolean())(s" Person${random.nextInt(4)}@example.com"),
      Option.when(random.nextBoolean())(s"note-${random.nextInt(3)}é")
    ) match
      case (ref, row) =>
        ref -> createdAt((random.nextInt(3) - 1).asJson)(row)

  private def sliceOf(db: RawDb, ref: String, field: String = "parentId"): Slice[Note] =
    new PartialEntityView(TypedDb.detached[Any](db), note).referencingByField(field, Ref(ref))

  /** What the tables, the runtime and earlier readers hold after some changes. */
  private final case class World(
      current: RawDb,
      pending: Vector[Commit],
      cursor: Int,
      seen: List[(Map[Ref, EntityInstance], Map[Ref, EntityInstance])],
      expected: Map[Ref, EntityInstance]
  )

  private def assertReadsAs(rows: Map[Ref, EntityInstance], expected: Map[Ref, EntityInstance]) =
    val refs = (0 until 8).map(index => Ref(s"note-${index}é"))
    assertEquals(rows.iterator.toMap, expected)
    assertEquals(rows.iterator.size, expected.size)
    assertEquals(rows.size, expected.size)
    assertEquals(rows.keySet, expected.keySet)
    assertEquals(refs.map(rows.get), refs.map(expected.get))
    assertEquals(
      EntityRows.newestFirst(rows).toList,
      expected.toList.sortBy((ref, row) => (readCreatedAt(row), ref))(using latestWindowOrder)
    )
    val stored: RawDb = Map(note.name -> rows)
    val inMemory: RawDb = Map(note.name -> expected)
    def answers(db: RawDb) =
      val typedDb = TypedDb.detached[Schema](db)
      val view = typedDb.view[Note]
      (
        view.all,
        view.count,
        view.where(_.text == "text-1"),
        view.where(_.email.isEmpty),
        view.referencing(_.parentId, RefTo[Note]("note-1é")),
        sliceOf(db, "note-1é"),
        sliceOf(db, "text-1", field = "text"),
        typedDb.notes.latest(3)
      )
    assertEquals(answers(stored), answers(inMemory))
    assertGroupsAs(rows, expected)
    // The order of events in the log depends on it, whatever the table holds.
    assertEquals(
      EntityRows.referencing(rows, "parentId", Set(Ref("note-1é"))).map(_._1).toList,
      expected.toList
        .collect { case (ref, row) if row("parentId").asString.contains("note-1é") => ref }
        .sortBy(_.value)
    )
    def pointingAtNote1(before: Map[Ref, EntityInstance]) =
      DependencyPath.refsPointingAt[Note](
        Set(Ref("note-1é")),
        Map(note.name -> before),
        Map(note.name -> before.removed(refs.head)),
        note,
        Some("parentId"),
        _.parentId.map(_.toRef)
      )
    assertEquals(pointingAtNote1(rows), pointingAtNote1(expected))
    expected.values.foreach { row =>
      val created = Event.EntityCreated(
        EventEnvelope(EventId("new"), Instant.EPOCH, TxnId("new"), None),
        note.name,
        Ref("new"),
        row.updated("email", row("email").asString.map(_.toUpperCase).asJson),
        Version(1)
      )
      def checked(db: RawDb) =
        Uniqueness.validate(Map(note.name -> note), db, List(created)).isRight
      assertEquals(checked(stored), checked(inMemory))
    }

  private def totals(
      rows: Map[Ref, EntityInstance],
      grouping: RowGrouping.Measured,
      groups: Set[Json]
  ): Map[Json, Try[Long]] =
    EntityRows
      .grouped(rows, grouping)
      .contributions(groups)
      .map((group, measures) => group -> measures.map(_.sum))

  private def assertGroupsAs(rows: Map[Ref, EntityInstance], expected: Map[Ref, EntityInstance]) =
    def answers(rows: Map[Ref, EntityInstance]) =
      val texts = List("text-0", "text-1", "missing").map(_.asJson).toSet
      val parents = List("note-0é", "note-1é", "missing").map(_.asJson).toSet
      def told[A](answers: Map[Json, Try[A]]) =
        answers.map((group, answer) => group -> answer.toEither.left.map(_.getMessage))
      (
        EntityRows.grouped(rows, emailLengths).groups,
        EntityRows.grouped(rows, emailPeriods).groups,
        Try(EntityRows.grouped(rows, failsOnOneGroup).groups).toEither.left.map(_.getMessage),
        told(totals(rows, emailLengths, texts)),
        told(totals(rows, failsOnOneGroup, parents)),
        told(EntityRows.grouped(rows, emailPeriods).contributions(parents)).map((group, periods) =>
          group -> periods.map(_.sorted)
        )
      )
    assertEquals(answers(rows), answers(expected))

  private def step(
      world: World,
      entities: StoredEntities,
      repo: EntityTableRepo,
      random: Random
  ): IO[World] =
    if world.pending.nonEmpty && random.nextInt(3) == 0 then
      repo.record(world.pending.head).as(world.copy(pending = world.pending.tail))
    else
      IO {
        val before = world.current(note.name)
        val (after, expected) =
          (0 to random.nextInt(3)).foldLeft((before, world.expected)) { case ((rows, plain), _) =>
            val (ref, row) = randomRow(random)
            if random.nextInt(4) == 0 then (rows.removed(ref), plain.removed(ref))
            else (rows.updated(ref, row), plain.updated(ref, row))
          }
        val state = entities.asCommitted(world.current.updated(note.name, after))
        val next = world.cursor + 1
        val commit = Commit(
          Nil,
          world.current,
          state,
          EventId(world.cursor.toString),
          EventId(next.toString)
        )
        World(
          state,
          world.pending :+ commit,
          next,
          (state(note.name) -> expected) :: (after -> expected) :: world.seen,
          expected
        )
      }

  private def assertDiffersAs(
      version: (Map[Ref, EntityInstance], Map[Ref, EntityInstance]),
      other: (Map[Ref, EntityInstance], Map[Ref, EntityInstance])
  ): Unit =
    val ((rows, expected), (otherRows, otherExpected)) = (version, other)
    val differing = (expected.keySet ++ otherExpected.keySet)
      .filter(ref => expected.get(ref) != otherExpected.get(ref))
    assertEquals(EntityRows.differing(rows, otherRows).toSet, differing)
    (expected.keySet ++ otherExpected.keySet + Ref("no such note")).foreach(ref =>
      assertEquals(EntityRows.isDifferentAt(Set(ref), rows, otherRows), differing(ref), ref)
    )

  (1 to 6).foreach { seed =>
    test(s"every version reads as it did when it was made, whatever the table holds: $seed"):
      val random = Random(seed)
      EventStore.open(Files.createTempFile("table-rows-", ".db")).use { store =>
        val repo = store.entityTables(tables)
        val entities = StoredEntities(tables, store.tableReads)
        val start =
          World(entities.reopen(Map.empty), Vector.empty, 0, Nil, Map.empty)
        fillTables(repo, CommittedState(Map.empty, EventId("0"), None)) *>
          (1 to 40).toList
            .foldLeftM(start) { (world, _) =>
              step(world, entities, repo, random)
                .flatTap(next => IO(random.shuffle(next.seen).take(3).foreach(assertReadsAs(_, _))))
                .flatTap(next =>
                  IO(
                    random
                      .shuffle(next.seen)
                      .take(4)
                      .combinations(2)
                      .foreach(pair => assertDiffersAs(pair.head, pair.last))
                  )
                )
                .map(next => next.copy(seen = next.seen.filter(_ => random.nextInt(8) > 0)))
                .flatTap(_ => IO.whenA(random.nextInt(4) == 0)(IO.blocking(System.gc())))
            }
            .map(_.seen.foreach(assertReadsAs(_, _)))
      }
  }

  test("a version stays the same for readers that run while the table moves on"):
    EventStore.open(Files.createTempFile("table-rows-", ".db")).use { store =>
      val repo = store.entityTables(tables)
      val entities = StoredEntities(tables, store.tableReads)
      val rows = (0 until 1_200).map(i => rowOf(Ref(f"note-$i%04d"), "first", None, None)).toMap
      val first: RawDb = Map(note.name -> rows)
      def rewritten(db: RawDb, text: String): RawDb =
        entities.asCommitted(
          db.updated(
            note.name,
            (0 until 1_200 by 7).foldLeft(db(note.name)) { (current, i) =>
              val ref = Ref(f"note-$i%04d")
              current + rowOf(ref, text, None, None)
            }
          )
        )
      for
        _ <- fillTables(repo, CommittedState(first, EventId("0"), None))
        stored = entities.reopen(first)
        current = AtomicReference(stored)
        writes = (1 to 30).toList.foldLeftM(stored) { (db, i) =>
          val next = rewritten(db, s"text-$i")
          repo
            .record(Commit(Nil, db, next, EventId((i - 1).toString), EventId(i.toString)))
            .as(next)
            .flatTap(moved => IO(current.set(moved)))
        }
        reads = IO
          .blocking {
            assertEquals(stored(note.name).iterator.toMap, rows)
            assertEquals(
              TypedDb.detached[Schema](stored).notes.where(_.text == "first").size,
              1_200
            )
            (0 until 1_200 by 7).foreach { i =>
              val ref = Ref(f"note-$i%04d")
              assertEquals(stored(note.name).get(ref), rows.get(ref))
            }
          }
          .replicateA_(8)
        comparisons = IO
          .blocking {
            val changed = (0 until 1_200 by 7).map(i => Ref(f"note-$i%04d")).toSet
            val passing = rewritten(stored, "passing")
            assertEquals(EntityRows.differing(stored(note.name), passing(note.name)).toSet, changed)
            val latest = current.get
            if latest ne stored then
              List(stored, passing).foreach(held =>
                assertEquals(
                  EntityRows.differing(latest(note.name), held(note.name)).toSet,
                  changed
                )
              )
          }
          .replicateA_(20)
        last <- (writes, reads, reads, comparisons).parMapN((last, _, _, _) => last)
      yield assertEquals(TypedDb.detached[Schema](last).notes.where(_.text == "text-30").size, 172)
    }

  test("two versions differ only in the rows that changed between them, found without the others"):
    EventStore.open(Files.createTempFile("table-rows-", ".db")).use { store =>
      val repo = store.entityTables(tables)
      def refOf(number: Int) = Ref(f"note-$number%04d")
      def noteOf(number: Int, text: String) = rowOf(refOf(number), text, None, None)
      val rows = (0 until 1_200).map(noteOf(_, "first")).toMap
      val first: RawDb = Map(note.name -> rows)
      val readCount = AtomicInteger()
      val countedReads = new TableReads:
        def read[A](select: Connection => A): A =
          val _ = readCount.incrementAndGet()
          store.tableReads.read(select)
      val entities = StoredEntities(tables, countedReads)
      type Rows = Map[Ref, EntityInstance]
      val steps = List[Rows => Rows](
        _ + noteOf(1, "changed"),
        _.removed(refOf(2)),
        _ + noteOf(3, "first"),
        _ + noteOf(2, "first") + noteOf(1_200, "added"),
        _ + noteOf(1, "first")
      )
      // For the version before each step, and the last one.
      val expected =
        List(Set(1_200), Set(1, 1_200), Set(1, 2, 1_200), Set(1, 2, 1_200), Set(1), Set())
      def assertDifferences(versions: List[Rows]): Unit =
        readCount.set(0)
        versions.zip(expected).foreach { (version, numbers) =>
          val refs = numbers.map(refOf)
          assertEquals(EntityRows.differing(version, versions.last).toSet, refs)
          assertEquals(EntityRows.differing(versions.last, version).toSet, refs)
          assert(refs.forall(ref => EntityRows.isDifferentAt(Set(ref), version, versions.last)))
          assert(!EntityRows.isDifferentAt(Set(refOf(500), refOf(9_999)), version, versions.last))
        }
        assert(readCount.get < 100, readCount.get)
      for
        _ <- fillTables(repo, CommittedState(first, EventId("0"), None))
        stored = entities.reopen(first)
        states = steps.scanLeft(stored)((before, change) =>
          entities.asCommitted(before.updated(note.name, change(before(note.name))))
        )
        versions = states.map(_(note.name))
        commits = states.zip(states.tail).zipWithIndex.map { case ((before, after), index) =>
          commitOf(index + 1, before, after)
        }
        _ <- IO.blocking(assertDifferences(versions))
        _ <- commits.traverse_(repo.record(_) *> IO.blocking(assertDifferences(versions)))
        unrelated <- IO.blocking(StoredEntities(tables, store.tableReads).open()(note.name))
      yield
        assertEquals(EntityRows.differing(versions.head, unrelated).toSet, Set(refOf(1_200)))
        assertEquals(EntityRows.differing(rows, versions(1)).toSet, Set(refOf(1)))
        assertEquals(EntityRows.differing(rows, rows + noteOf(3, "first")).toSet, Set.empty[Ref])
    }

  test("rows in memory differ only at the refs whose row differs"):
    val (changed, first) = rowOf(Ref("changed"), "first", None, None)
    val (same, unchanged) = rowOf(Ref("same"), "first", None, None)
    val (_, second) = rowOf(changed, "second", None, None)
    val before = Map(changed -> first, same -> unchanged)
    val after = Map(changed -> second, same -> unchanged, Ref("added") -> first)
    assert(EntityRows.isDifferentAt(Set(changed, same), before, after))
    assert(EntityRows.isDifferentAt(Set(Ref("added")), before, after))
    assert(!EntityRows.isDifferentAt(Set(same, Ref("missing")), before, after))
    assert(!EntityRows.isDifferentAt(Set.empty, before, after))
    assert(!EntityRows.isDifferentAt(Set(changed), before, before))

  test("rows that a run tracks are read through their index"):
    EventStore.open(Files.createTempFile("table-rows-", ".db")).use { store =>
      val target = Ref("note-0000")
      val rows = (0 until 1_200)
        .map(i => rowOf(Ref(f"note-$i%04d"), s"text-$i", None, Option.when(i < 3)(target.value)))
        .toMap
      val first: RawDb = Map(note.name -> rows)
      val readCount = AtomicInteger()
      val countedReads = new TableReads:
        def read[A](select: Connection => A): A =
          val _ = readCount.incrementAndGet()
          store.tableReads.read(select)
      def view(db: RawDb) = TypedDb.detached[Schema](db).view[Note]
      val emailKey = note.uniqueness.head
      val reads = List[(String, RawDb => Any)](
        "where" -> (view(_).where(_.text == "text-7").map(_.id)),
        "referencing" -> (view(_).referencing(_.parentId, RefTo[Note](target.value)).size),
        "count" -> (view(_).count),
        "grouped" -> (db => totals(db(note.name), emailLengths, Set("text-7".asJson))),
        "sharing" -> (db =>
          EntityRows.sharing(db(note.name), emailKey)(Uniqueness.keyValues(note, emailKey, _))
        ),
        "settling" -> (db =>
          EntityRows.settling(db(note.name))(_ => true).get(target).map(_("text"))
        )
      )
      for _ <- fillTables(store.entityTables(tables), CommittedState(first, EventId("0"), None))
      yield
        def stored() = StoredEntities(tables, countedReads).reopen(first)
        def answersAndReadCounts(rows: () => RawDb) = reads.map { (name, read) =>
          val db = rows()
          readCount.set(0)
          (name, read(db), readCount.get)
        }
        assertEquals(
          answersAndReadCounts(() => TrackingDb(TypedDb.detached(stored())).rawDb),
          answersAndReadCounts(stored)
        )
    }

  private val counted = Ref("note-1é")

  private def commitOf(number: Int, before: RawDb, after: RawDb): Commit =
    Commit(Nil, before, after, EventId(s"${number - 1}"), EventId(s"$number"))

  private def heldRowCount(db: RawDb): Int = db(note.name) match
    case rows: TableRows => rows.heldRowCount
    case other => fail(s"rows held in memory: $other")

  test("no difference is missed when the table moves on during the comparison"):
    EventStore.open(Files.createTempFile("table-rows-", ".db")).use { store =>
      val repo = store.entityTables(tables)
      val entities = StoredEntities(tables, store.tableReads)
      val versionCount = 1_500
      def refOf(number: Int) = Ref(s"note-$number")
      def versionAfter(before: RawDb, number: Int): RawDb =
        entities.asCommitted(
          before.updated(
            note.name,
            before(note.name) + rowOf(refOf(number), "added", None, None)
          )
        )
      val inTable = AtomicInteger(0)
      // The last version is the slowest to walk, so the table moves meanwhile.
      def missed(versions: Vector[RawDb]): Set[Ref] =
        val number = inTable.get
        val found = versions(number)(note.name) match
          case rows: IndexedRows => rows.mayDifferFrom(versions.last(note.name))
          case _ => None
        (number + 1 to versionCount).map(refOf).toSet -- found.getOrElse(Set.empty)
      for
        _ <- fillTables(repo, CommittedState(Map.empty, EventId("0"), None))
        versions = (1 to versionCount).scanLeft(entities.reopen(Map.empty))(versionAfter).toVector
        moves = (1 to versionCount).toList.traverse_(number =>
          repo.record(commitOf(number, versions(number - 1), versions(number))) *>
            IO(inTable.set(number))
        )
        comparisons = IO.blocking(
          Iterator
            .continually(missed(versions))
            .takeWhile(_ => inTable.get < versionCount)
            .foldLeft(Set.empty[Ref])(_ ++ _)
        )
        (missedRefs, _) <- comparisons.both(moves)
      yield assertEquals(missedRefs, Set.empty[Ref])
    }

  test("a version held across many commits keeps no more rows as they go on"):
    EventStore.open(Files.createTempFile("table-rows-", ".db")).use { store =>
      val repo = store.entityTables(tables)
      val entities = StoredEntities(tables, store.tableReads)
      val first: RawDb = Map(note.name -> Map(rowOf(counted, "text-0", None, None)))
      def commit(before: RawDb, number: Int): IO[RawDb] =
        val row = rowOf(counted, s"text-$number", None, None)
        val after = entities.asCommitted(before.updated(note.name, before(note.name) + row))
        repo.record(commitOf(number, before, after)).as(after)
      // The collector alone decides when it reports a version that nothing holds.
      def commitUntilMerged(held: RawDb, db: RawDb, number: Int): IO[RawDb] =
        if heldRowCount(held) <= 2 || number > 300 then IO.pure(db)
        else
          IO.blocking(System.gc()) *> IO.sleep(20.millis) *>
            commit(db, number).flatMap(commitUntilMerged(held, _, number + 1))
      for
        _ <- fillTables(repo, CommittedState(first, EventId("0"), None))
        held = entities.reopen(first)
        next <- (1 to 200).toList.foldLeftM(held)(commit)
        last <- commitUntilMerged(held, next, 201)
      yield
        // Its own row, and the one of the version that the last commit left.
        assertEquals(heldRowCount(held), 2)
        assertReadsAs(held(note.name), first(note.name))
        assertEquals(last(note.name).size, 1)
    }

  test("reads on every compute thread during a slow change leave it a thread to finish on"):
    EventStore.open(Files.createTempFile("table-rows-", ".db")).use { store =>
      val first: RawDb = Map(note.name -> Map(rowOf(counted, "text-0", None, None)))
      val reads = TableReads.SwitchableReads()
      val opened = IO.pure(store.tableReads)
      for
        _ <- fillTables(store.entityTables(tables), CommittedState(first, EventId("0"), None))
        _ <- reads.during(IO.unit)(opened)
        notes = TypedDb
          .detached[Schema](StoredEntities(tables, reads).reopen(first))
          .notes
        started <- IO.deferred[Unit]
        change <- reads.during(started.complete(()) *> IO.sleep(300.millis))(opened).start
        _ <- started.get
        counts <- IO((notes.count, notes.all.size)).parReplicateA(64).timeout(20.seconds)
        _ <- change.joinWithNever
      yield assertEquals(counts.distinct, List((1, 1)))
    }

  test("every version reads the same after its table refused the next one"):
    val path = Files.createTempFile("table-rows-", ".db")
    EventStore.open(path).use { store =>
      val repo = store.entityTables(tables)
      val entities = StoredEntities(tables, store.tableReads)
      val versions = List("text-0", "text-1", "text-2")
        .map(text => Map(rowOf(counted, text, None, None)))
      val first: RawDb = Map(note.name -> versions.head)
      val refuseNotes =
        "CREATE TRIGGER refuse BEFORE INSERT ON entity_note BEGIN SELECT RAISE(ABORT, 'refused'); END"
      for
        _ <- fillTables(repo, CommittedState(first, EventId("0"), None))
        stored = entities.reopen(first)
        states = versions.tail.scanLeft(stored)((before, rows) =>
          entities.asCommitted(before.updated(note.name, before(note.name) ++ rows))
        )
        _ <- repo.record(commitOf(1, states(0), states(1)))
        _ <- IO.blocking(
          Using.resource(DriverManager.getConnection(s"jdbc:sqlite:$path"))(connection =>
            Using.resource(connection.createStatement())(_.execute(refuseNotes): Unit)
          )
        )
        refused <- repo.record(commitOf(2, states(1), states(2))).attempt
      yield
        assert(refused.left.exists(_.getMessage.contains("refused")), refused)
        states.zip(versions).foreach((state, rows) => assertReadsAs(state(note.name), rows))
    }

  test("a version decodes its rows once while something holds them"):
    EventStore.open(Files.createTempFile("table-rows-", ".db")).use { store =>
      val first: RawDb = Map(note.name -> Map(rowOf(counted, "text-0", None, None)))
      for _ <- fillTables(store.entityTables(tables), CommittedState(first, EventId("0"), None))
      yield
        val stored = StoredEntities(tables, store.tableReads).reopen(first)
        List(first, stored).foreach { db =>
          val decoded = db.all(note)
          assertEquals(decoded.map(_.ref), List(counted))
          assert(db.all(note) eq decoded)
          assert(TrackingDb(TypedDb.detached(db)).rawDb.all(note) eq decoded)
        }
    }

  test("a commit whose rows left their table is refused by the name of its entity"):
    EventStore.open(Files.createTempFile("table-rows-", ".db")).use { store =>
      IO {
        val entities = StoredEntities(tables, store.tableReads)
        val stored = entities.reopen(Map.empty)
        assertEquals(stored.keySet, Set(note.name))
        List(stored.updated(note.name, Map.empty), stored - note.name).foreach { rows =>
          val error = intercept[IllegalStateException](entities.asCommitted(rows))
          assertEquals(error.getMessage, "the rows of note do not come from its table")
        }
      }
    }

  test("rows that do not decode, and rows that share a unique key, are found like rows in memory"):
    val emailKey = note.uniqueness.head
    def rowWith(ref: String, email: String) = rowOf(Ref(ref), "text", Some(email), None)
    val (brokenRef, broken) = rowWith("broken", "c@example.com")
    val rows = Map(
      rowWith("first", "a@example.com"),
      rowWith("second", "A@example.com"),
      rowWith("third", "b@example.com"),
      brokenRef -> broken.removed("text")
    )
    def sharing(rows: Map[Ref, EntityInstance]) =
      EntityRows
        .sharing(rows, emailKey)(Uniqueness.keyValues(note, emailKey, _))
        .map((first, second) => Set(first, second))
    EventStore.open(Files.createTempFile("table-rows-", ".db")).use { store =>
      val first: RawDb = Map(note.name -> rows)
      for _ <- fillTables(store.entityTables(tables), CommittedState(first, EventId("0"), None))
      yield
        val stored = StoredEntities(tables, store.tableReads).reopen(first)(note.name)
        List(rows, stored).foreach { rows =>
          assertEquals(sharing(rows), Some(Set(Ref("first"), Ref("second"))))
          assertEquals(EntityRows.undecodable(note, rows).map(_._1), List(brokenRef))
          assertEquals(EntityRows.count(note, rows), 3)
        }
        val alsoBroken = stored.updated(Ref("third"), broken.removed("text"))
        assertEquals(
          EntityRows.undecodable(note, alsoBroken).map(_._1).toSet,
          Set(brokenRef, Ref("third"))
        )
        assertEquals(sharing(alsoBroken), Some(Set(Ref("first"), Ref("second"))))
        assertEquals(sharing(stored.removed(Ref("second"))), None)
    }

  test("rows are counted once, and those that point at a target are found without a read for each"):
    EventStore.open(Files.createTempFile("table-rows-", ".db")).use { store =>
      val target = Ref("note-0000")
      val rows = (0 until 1_200)
        .map(i => rowOf(Ref(f"note-$i%04d"), "text", None, Option.when(i < 40)(target.value)))
        .toMap
      val first: RawDb = Map(note.name -> rows)
      val readCount = AtomicInteger()
      val countedReads = new TableReads:
        def read[A](select: Connection => A): A =
          val _ = readCount.incrementAndGet()
          store.tableReads.read(select)
      def countingReads[A](read: => A): (A, Int) =
        readCount.set(0)
        val answer = read
        (answer, readCount.get)
      for _ <- fillTables(store.entityTables(tables), CommittedState(first, EventId("0"), None))
      yield
        val stored = StoredEntities(tables, countedReads).reopen(first)
        val changed =
          stored.updated(note.name, stored(note.name) + rowOf(target, "changed", None, None))
        assertEquals(EntityRows.count(note, stored(note.name)), 1_200)
        assertEquals(countingReads(EntityRows.count(note, stored(note.name))), (1_200, 0))
        assertEquals(
          countingReads(sliceOf(stored, target.value).rowsOrEmpty.size),
          (40, 1)
        )
        assertEquals(
          countingReads(
            DependencyPath
              .refsPointingAt[Note](
                Set(target),
                stored,
                changed,
                note,
                Some("parentId"),
                _.parentId.map(_.toRef)
              )
              .size
          ),
          // The target stopped pointing at itself, so only its row is looked up.
          (39, 2)
        )
    }

  test("the newest rows come from the start of their index, across pages and uncommitted changes"):
    EventStore.open(Files.createTempFile("table-rows-", ".db")).use { store =>
      def rowAt(number: Int, time: Json) =
        val (ref, row) = rowOf(Ref(f"note-$number%04d"), "text", None, None)
        ref -> createdAt(time)(row)
      val (surrogatePair, privateUse) = (Ref("note-\uD83D\uDE00"), Ref("note-\uE000"))
      // Many rows share each time, and the extremes keep their place.
      val rows = (0 until 1_200).map(i => rowAt(i, (i / 400).asJson)).toMap ++
        List(rowAt(2_000, Long.MaxValue.asJson), rowAt(2_001, Long.MinValue.asJson)) ++
        List(surrogatePair, privateUse).map(
          rowOf(_, "text", None, None) match
            case (ref, row) => ref -> createdAt(9.asJson)(row)
        )
      val first: RawDb = Map(note.name -> rows)
      val readCount = AtomicInteger()
      val countedReads = new TableReads:
        def read[A](select: Connection => A): A =
          val _ = readCount.incrementAndGet()
          store.tableReads.read(select)
      for _ <- fillTables(store.entityTables(tables), CommittedState(first, EventId("0"), None))
      yield
        val stored = StoredEntities(tables, countedReads).reopen(first)(note.name)
        def refsOf(rows: Map[Ref, EntityInstance]) = EntityRows.newestFirst(rows).map(_._1)
        assertEquals(refsOf(stored).take(20).toList, refsOf(rows).take(20).toList)
        assertEquals(readCount.get, 1)
        assertEquals(refsOf(stored).slice(1, 3).toList, List(privateUse, surrogatePair))
        val changes = List(rowAt(3, 2.asJson), rowAt(1_300, 1.asJson), rowAt(1_301, Json.Null))
        def changed(rows: Map[Ref, EntityInstance]) =
          changes.foldLeft(rows)(_ + _) - Ref("note-0800") - Ref("note-0100")
        assertEquals(refsOf(changed(stored)).toList, refsOf(changed(rows)).toList)
        assertEquals(refsOf(changed(stored)).toList.size, 1_204)
    }

  test("a unique key compares numbers by value, whatever their text"):
    EventStore.open(Files.createTempFile("table-rows-", ".db")).use { store =>
      val seat = EntityDef[Map[String, Double]](
        EntityName("seat"),
        Map("row" -> FieldDef.Num(required = true, NumberKind.Decimal)),
        uniqueness = List(UniqueKey(List("row")))
      )
      val seats =
        EntityTables.of(List(seat), Nil, InvariantSet.empty, Right(TestBuild("test")))
      val rows: RawDb = Map(seat.name -> Map(Ref("first") -> Map("row" -> Json.fromInt(1))))
      def created(row: Double) = Event.EntityCreated(
        EventEnvelope(EventId("new"), Instant.EPOCH, TxnId("new"), None),
        seat.name,
        Ref("new"),
        Map("row" -> Json.fromDoubleOrNull(row)),
        Version(1)
      )
      for _ <- fillTables(store.entityTables(seats), CommittedState(rows, EventId("0"), None))
      yield
        val stored = StoredEntities(seats, store.tableReads).reopen(rows)
        def isAccepted(row: Double) =
          Uniqueness.validate(Map(seat.name -> seat), stored, List(created(row))).isRight
        assertEquals((isAccepted(1.0), isAccepted(1.5)), (false, true))
    }

  private val project = EntityName("project")

  private def groupedRows(grouping: RowGrouping[?], rows: Map[Ref, EntityInstance])(
      check: Map[Ref, EntityInstance] => Unit
  ): IO[Unit] =
    val definition = EntityDef[Json](
      project,
      Map(
        "group" -> FieldDef.Json(required = true),
        "size" -> FieldDef.Num(required = true, NumberKind.Integer)
      )
    )
    val projects =
      EntityTables.of(
        List(definition),
        Nil,
        TestInvariants.grouping(definition, grouping),
        Right(TestBuild("test"))
      )
    EventStore.open(Files.createTempFile("table-rows-", ".db")).use { store =>
      val state: RawDb = Map(project -> rows)
      for _ <- fillTables(store.entityTables(projects), CommittedState(state, EventId("0"), None))
      yield List(rows, StoredEntities(projects, store.tableReads).reopen(state)(project))
        .foreach(check)
    }

  private def sized(ref: String, group: Json, size: Int): (Ref, EntityInstance) =
    Ref(ref) -> Map("group" -> group, "size" -> size.asJson)

  private val sizes = RowGrouping.Measured(
    project,
    row => Some(RowMembership(row("group"), row("size").asNumber.flatMap(_.toLong)))
  )

  test("groups compare numbers by value, whatever their text, and many are read like few"):
    val rows = Map(sized("a", 1.asJson, 2), sized("b", 1.0.asJson, 3)) ++
      (2 to 600).map(group => sized(s"c$group", group.asJson, group))
    groupedRows(sizes, rows) { rows =>
      val few = Set(1.0.asJson, 7.asJson)
      val many = (1 to 500).map(_.asJson).toSet
      assertEquals(
        totals(rows, sizes, few),
        Map(1.0.asJson -> Success(5L), 7.asJson -> Success(7L))
      )
      assertEquals(
        totals(rows, sizes, many),
        (2 to 500).map(group => group.asJson -> Success(group.toLong)).toMap +
          (1.asJson -> Success(5L))
      )
      assertEquals(EntityRows.grouped(rows, sizes).groups.size, 600)
    }

  test("a total is the same in memory and in a table, below zero and past 64 bits"):
    def total(sizes: Long*) =
      val measured = RowGrouping.Measured(
        project,
        row => Some(RowMembership(1.asJson, row("size").asNumber.flatMap(_.toLong)))
      )
      val rows = sizes.zipWithIndex.map((size, index) =>
        Ref(s"r$index") -> Map("group" -> 1.asJson, "size" -> size.asJson)
      )
      groupedRows(measured, rows.toMap)(rows =>
        assertEquals(
          totals(rows, measured, Set(1.asJson)),
          Map(1.asJson -> Success(sizes.sum))
        )
      )
    total(-5, 3) *> total(-5_000_000_000L, -1, 7_000_000_000L) *>
      total(Long.MaxValue, Long.MaxValue, 5)

  test("a row without a contribution fails its group, and one without a group fails them all"):
    val failing = RowGrouping.Measured(
      project,
      row =>
        if row("group") == 0.asJson then throw IllegalArgumentException("no group")
        else
          Some(
            RowMembership(
              row("group"),
              if row("size") == 0.asJson then throw IllegalArgumentException("no size")
              else row("size").asNumber.flatMap(_.toLong)
            )
          )
    )
    val stored = Map(
      sized("good", 1.asJson, 2),
      sized("noSize", 1.asJson, 0),
      sized("elsewhere", 2.asJson, 3)
    )
    groupedRows(failing, stored + sized("noGroup", 0.asJson, 1)) { rows =>
      def answers(rows: Map[Ref, EntityInstance]) =
        val found = totals(rows, failing, Set(1.asJson, 2.asJson))
        List(1, 2).map(group => found(group.asJson).toEither.left.map(_.getMessage))
      val grouped = rows - Ref("noGroup")
      assertEquals(answers(rows), List(Left("no group"), Left("no group")))
      assertEquals(
        intercept[IllegalArgumentException](EntityRows.grouped(rows, failing).groups).getMessage,
        "no group"
      )
      assertEquals(answers(grouped), List(Left("no size"), Right(3L)))
      assertEquals(EntityRows.grouped(grouped, failing).groups, Set(1.asJson, 2.asJson))
      assertEquals(answers(grouped - Ref("noSize")), List(Right(2L), Right(3L)))
      assertEquals(answers(grouped + sized("noSize", 1.asJson, 4)), List(Right(6L), Right(3L)))
      assertEquals(
        answers(grouped + sized("noSize", 2.asJson, 0)),
        List(Right(2L), Left("no size"))
      )
    }

  test("a group comes as one of its rows writes it"):
    val rowAndSeat = Json.obj("row" -> 1.asJson, "column" -> 100.asJson)
    val rows = Map(
      sized("a", 100.asJson, 1),
      sized("b", "100".asJson, 1),
      sized("c", rowAndSeat, 1),
      sized("d", 100.asJson, 1)
    )
    groupedRows(sizes, rows) { rows =>
      def written(rows: Map[Ref, EntityInstance]) =
        EntityRows.grouped(rows, sizes).groups.map(_.noSpaces)
      val others = Set("\"100\"", """{"row":1,"column":100}""")
      assertEquals(written(rows), others + "100")
      assertEquals(written(rows - Ref("a")), others + "100")
      assertEquals(written(rows - Ref("a") - Ref("d")), others)
      assertEquals(written(rows - Ref("a") + sized("d", 100.0.asJson, 1)), others + "100.0")
    }

  test("rows are grouped by a grouping that their table does not know"):
    val unknown = RowGrouping.Measured(project, sizes.membershipOf)
    groupedRows(sizes, Map(sized("a", 1.asJson, 2), sized("b", 2.asJson, 3))) { rows =>
      assertEquals(totals(rows, unknown, Set(2.asJson)), Map(2.asJson -> Success(3L)))
      assertEquals(EntityRows.grouped(rows, unknown).groups, Set(1.asJson, 2.asJson))
    }

  test("a value that is no row makes a map of its own"):
    EventStore.open(Files.createTempFile("table-rows-", ".db")).use { store =>
      val first: RawDb = Map(note.name -> Map(rowOf(counted, "text-0", None, None)))
      for _ <- fillTables(store.entityTables(tables), CommittedState(first, EventId("0"), None))
      yield
        val rows = StoredEntities(tables, store.tableReads).reopen(first)(note.name)
        assertEquals(
          rows.updated[Any](Ref("other"), "no row"),
          first(note.name).updated[Any](Ref("other"), "no row")
        )
    }

object TableRowsSpec:
  @unbounded
  @uniqueKeysNormalized("email")
  final case class Note(
      id: RefTo[Note],
      createdAt: Instant,
      updatedAt: Instant,
      text: String,
      email: Option[String],
      parentId: Option[RefTo[Note]]
  ) extends Entity[Note] derives MarcelCodec, MarcelEntity:
    def replies(using db: TypedDb[Schema]): List[Note] =
      db.notes.where(_.parentId.contains(this.id))
    def parent(using db: TypedDb[Schema]): Option[Note] = parentId.flatMap(_.resolve)

  final case class Schema(notes: Note)
