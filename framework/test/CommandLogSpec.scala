package marcel.test

import java.time.Instant

import cats.data.NonEmptyList
import cats.effect.{Deferred, IO}
import cats.syntax.all.*
import io.circe.syntax.*
import io.circe.Json
import marcel.async.*
import marcel.core.*
import marcel.effects.*
import marcel.entity.*
import marcel.evolution.MigrationRegistry
import marcel.i18n.TestMessages
import marcel.jobs.*
import marcel.read.*
import marcel.rules.InvariantSet
import marcel.runtime.*
import marcel.runtime.db.{EntityTables, StoredEntities}
import marcel.runtime.store.EventStore
import marcel.write.Projection
import munit.{CatsEffectSuite, ScalaCheckSuite}
import org.scalacheck.Gen
import org.scalacheck.Prop.forAll

import java.nio.file.{Files, Path}

/** Command lookup and commit rebuild over a real SQLite log. */
class CommandLogSpec extends CatsEffectSuite, ScalaCheckSuite:

  override def scalaCheckTestParameters =
    super.scalaCheckTestParameters.withMinSuccessfulTests(25)

  // Generators

  private val idGen: Gen[String] = Gen.uuid.map(_.toString)

  private def envelopeGen(txn: TxnId): Gen[EventEnvelope] =
    for
      id <- idGen.map(EventId(_))
      t <- Gen.choose(0L, Long.MaxValue / 4)
    yield EventEnvelope(id = id, t = Instant.ofEpochMilli(t), txn = txn, causation = None)

  private val nonEmptyStr: Gen[String] =
    Gen.alphaNumStr.suchThat(_.nonEmpty).map(_.take(20))

  /** A "command txn" is a CommandInvoked event followed by zero or more consequents, all sharing
    * the same envelope.txn. Models how the runtime appends commands.
    *
    * `consequentGen` produces ANY of the entity event kinds a handler might draft — exercises that
    * the dedup index groups by txn regardless of consequent shape.
    */
  private def consequentGen(txn: TxnId): Gen[Event] =
    for
      eventEnvelope <- envelopeGen(txn)
      entity <- nonEmptyStr.map(EntityName(_))
      ref <- nonEmptyStr.map(Ref(_))
      event <- Gen.oneOf(
        Gen.const(
          Event.EntityCreated(
            eventEnvelope,
            entity,
            Ref(eventEnvelope.id.value),
            Map.empty,
            Version(1)
          ): Event
        ),
        Gen.const(Event.FieldUpdated(eventEnvelope, entity, ref, Map.empty, Version(1)): Event),
        Gen.const(Event.EntityDeleted(eventEnvelope, entity, ref, Version(1)): Event)
      )
    yield event

  private val cmdTxnGen: Gen[(ClientReqId, List[Event])] =
    for
      txn <- idGen.map(TxnId(_))
      clientReqId <- nonEmptyStr.map(ClientReqId(_))
      cmdName <- nonEmptyStr.map(CommandName(_))
      cmdEventEnvelope <- envelopeGen(txn)
      consequentCount <- Gen.choose(0, 3)
      consequents <- Gen.listOfN(consequentCount, consequentGen(txn))
    yield
      val cmd: Event = Event.CommandInvoked(cmdEventEnvelope, cmdName, Map.empty, None, clientReqId)
      (clientReqId, cmd :: consequents)

  /** Same shape but as a rejection (no consequents). */
  private val rejTxnGen: Gen[(ClientReqId, List[Event])] =
    for
      txn <- idGen.map(TxnId(_))
      clientReqId <- nonEmptyStr.map(ClientReqId(_))
      cmdName <- nonEmptyStr.map(CommandName(_))
      eventEnvelope <- envelopeGen(txn)
      code <- nonEmptyStr
      message <- nonEmptyStr
    yield
      val rej: Event =
        Event.CommandRejected(
          eventEnvelope,
          cmdName,
          Map.empty,
          None,
          List(OperationError.Form(code, TestMessages.text(message))),
          ClientReqId("client-x")
        )
      val rejWithThisId: Event = rej match
        case r: Event.CommandRejected => r.copy(clientReqId = clientReqId)
        case other => other
      (clientReqId, List(rejWithThisId))

  /** Generates a sequence of command txns with PAIRWISE-DISTINCT clientReqIds — this mirrors the
    * runtime invariant (lock-protected dedup ensures no two distinct txns share a clientReqId).
    */
  private val distinctClientReqIdTxnsGen: Gen[List[(ClientReqId, List[Event])]] =
    for
      n <- Gen.choose(0, 12)
      txns <- Gen.listOfN(n, Gen.oneOf(cmdTxnGen, rejTxnGen))
    yield
      // Filter out duplicates by clientReqId, keeping the first occurrence.
      val seen = scala.collection.mutable.Set.empty[ClientReqId]
      txns.filter { case (id, _) =>
        if seen.contains(id) then false
        else
          seen += id; true
      }

  property("readCommand returns exactly the events of the transaction that accepted each command"):
    forAll(distinctClientReqIdTxnsGen) { txns =>
      withStore { store =>
        for
          _ <- store.append(txns.flatMap(_._2))
          found <- txns.traverse((id, _) => store.readCommand(id))
          unknown <- store.readCommand(ClientReqId("never-sent"))
        yield
          assertEquals(found, txns.map((_, events) => Some(events)))
          assertEquals(unknown, None)
      }.unsafeRunSync()
    }

  test("readPage walks the log in order and ends with an empty page"):
    withStore { store =>
      val events = (1 to 5).toList.flatMap(things)
      for
        _ <- store.append(events)
        first <- store.readPage(0L, 3)
        rest <- store.readPage(first.last._1, 100)
        end <- store.readPage(rest.last._1, 100)
      yield
        assertEquals(first.map(_._2), events.take(3))
        assertEquals(rest.map(_._2), events.drop(3))
        assertEquals(end, Nil)
    }

  private def accepted(number: Int): Event = acceptedAs(s"request-$number", number)

  private def acceptedAs(id: String, number: Int): Event =
    Event.CommandInvoked(
      EventEnvelope(EventId(f"command-$number%05d"), Instant.EPOCH, TxnId(s"txn-$number"), None),
      CommandName("create_thing"),
      Map.empty,
      None,
      ClientReqId(id)
    )

  test("command ids are read in pages"):
    withStore { store =>
      for
        _ <- store.append((1 to 5).toList.map(accepted))
        first <- store.commandIdsAfter(None, 3)
        rest <- store.commandIdsAfter(first.lastOption, 3)
        end <- store.commandIdsAfter(rest.lastOption, 3)
      yield
        assertEquals(first.map(_.value), List("request-1", "request-2", "request-3"))
        assertEquals(rest.map(_.value), List("request-4", "request-5"))
        assertEquals(end, Nil)
    }

  test("find answers the same before and after the ids are loaded"):
    withStore { store =>
      val logged = (1 to 2_500).toList.map(accepted)
      for
        _ <- store.append(logged)
        log <- CommandLog.create(store, Map.empty, MigrationRegistry.empty)
        before <- log.find(ClientReqId("request-7"))
        _ <- log.loadIds
        after <- logged.indices.toList.traverse(index =>
          log.find(ClientReqId(s"request-${index + 1}"))
        )
        unknown <- log.find(ClientReqId("request-9000"))
        _ <- log.append(NonEmptyList.one(accepted(9_000)))
        appended <- log.find(ClientReqId("request-9000"))
      yield
        assertEquals(before, Some(List(accepted(7))))
        assertEquals(after, logged.map(event => Some(List(event))))
        assertEquals(unknown, None)
        assertEquals(appended, Some(List(accepted(9_000))))
    }

  test("any text that a client sent as an id is found once the ids are loaded"):
    withStore { store =>
      val ids = List("", "a\ud800", "a\u0000b", "0198a0a0-0000-7000-8000-0000000000ff", "\u00e9")
      val numbers = ids.indices.toList
      for
        _ <- store.append(ids.zip(numbers).map(acceptedAs))
        log <- CommandLog.create(store, Map.empty, MigrationRegistry.empty)
        _ <- log.loadIds
        found <- ids.traverse(id => log.find(ClientReqId(id)))
      yield assertEquals(
        found.map(_.map(_.map(_.envelope.id))),
        numbers.map(number => Some(List(EventId(f"command-$number%05d"))))
      )
    }

  // Of 2,500 ids, `request-999` sorts last, so it is not on the first page.
  private def assertFindsAll(log: CommandLog, added: Event): IO[Unit] =
    for
      unread <- log.find(ClientReqId("request-999"))
      _ <- log.append(NonEmptyList.one(added))
      appended <- CommandLog.commandIdOf(added).traverse(log.find)
      unknown <- log.find(ClientReqId("never-sent"))
    yield
      assertEquals(unread, Some(List(accepted(999))))
      assertEquals(appended, Some(Some(List(added))))
      assertEquals(unknown, None)

  test("while a page of ids is missing, every logged command is found"):
    withStore { store =>
      for
        reached <- Deferred[IO, Unit]
        release <- Deferred[IO, Unit]
        paused = new DelegatingEventStore(store):
          override private[marcel] def commandIdsAfter(previous: Option[ClientReqId], limit: Int) =
            (reached.complete(()) *> release.get).whenA(previous.nonEmpty) *>
              super.commandIdsAfter(previous, limit)
        _ <- store.append((1 to 2_500).toList.map(accepted))
        log <- CommandLog.create(paused, Map.empty, MigrationRegistry.empty)
        _ <- log.loadIds.background.use { loaded =>
          for
            _ <- reached.get
            _ <- assertFindsAll(log, accepted(3_000))
            _ <- release.complete(())
            _ <- loaded.flatMap(_.embedNever)
            _ <- assertFindsAll(log, accepted(3_001))
            during <- log.find(ClientReqId("request-3000"))
          yield assertEquals(during, Some(List(accepted(3_000))))
        }
      yield ()
    }

  test("after a page of ids failed, every logged command is found"):
    withStore { store =>
      val failing = new DelegatingEventStore(store):
        override private[marcel] def commandIdsAfter(previous: Option[ClientReqId], limit: Int) =
          IO.raiseWhen(previous.nonEmpty)(new RuntimeException("no second page")) *>
            super.commandIdsAfter(previous, limit)
      for
        _ <- store.append((1 to 2_500).toList.map(accepted))
        log <- CommandLog.create(failing, Map.empty, MigrationRegistry.empty)
        load <- log.loadIds.attempt
        _ <- assertFindsAll(log, accepted(3_000))
      yield assertEquals(load.left.map(_.getMessage), Left("no second page"))
    }

  test("only an accepted or rejected command has a command id"):
    val List(invoked, created) = things(1): @unchecked
    val rejected = Event.CommandRejected(
      invoked.envelope,
      CommandName("create"),
      Map.empty,
      None,
      Nil,
      ClientReqId("refused")
    )
    assertEquals(
      List(invoked, rejected, created).map(CommandLog.commandIdOf),
      List(Some(ClientReqId("req-1")), Some(ClientReqId("refused")), None)
    )

  test("once the ids are loaded, a new command does not read the log"):
    withStore { store =>
      for
        log <- CommandLog.create(store, Map.empty, MigrationRegistry.empty)
        _ <- log.loadIds
        // Only a read of the store finds what did not go through the log.
        _ <- store.append(List(accepted(1)))
        found <- log.find(ClientReqId("request-1"))
      yield assertEquals(found, None)
    }

  test("rebuild replays across pages and restores the state around each command"):
    withStore { store =>
      val commands = (1 to 1_200).toList.map(things)
      val wanted = List(1, 700, 1_200)
      for
        _ <- store.append(commands.flatten)
        log <- CommandLog.create(store, Map.empty, MigrationRegistry.empty)
        current = stateOf(commands.flatten)
        commits <- log.rebuild(wanted.map(n => commands(n - 1)), current)
        none <- log.rebuild(Nil, current)
      yield
        assertEquals(none, Nil)
        assertEquals(commits.size, wanted.size)
        wanted.foreach { n =>
          val commit = commits.find(_.events == commands(n - 1)).get
          assertEquals(
            withoutEmpty(commit.before),
            Projection.projectAll(commands.take(n - 1).flatten, Map.empty)
          )
          assertEquals(commit.after, Projection.projectAll(commands.take(n).flatten, Map.empty))
          assertEquals(commit.cursor, commands(n - 1).last.envelope.id)
          assertEquals(
            commit.baseCursor,
            commands.take(n - 1).lastOption.fold(EventId.logStart)(_.last.envelope.id)
          )
        }
    }

  test("rebuild fails when a command is not in the log"):
    withStore { store =>
      for
        _ <- store.append(things(1))
        log <- CommandLog.create(store, Map.empty, MigrationRegistry.empty)
        attempt <- log.rebuild(List(things(2)), stateOf(things(1))).attempt
      yield assert(attempt.left.exists(_.isInstanceOf[IllegalStateException]), attempt)
    }

  property("rebuild over stored rows gives the states of a whole replay, in any order"):
    val defs = List("thing", "other")
      .map(EntityName(_))
      .map(name =>
        name -> EntityDef[Json](
          name,
          List("a", "b").map(_ -> FieldDef.Num(false, NumberKind.Integer)).toMap
        )
      )
      .toMap
    forAll(rowTxnsGen) { txns =>
      withStore { store =>
        val events = txns.flatten
        for
          _ <- store.append(events)
          current <- stored(store, defs, stateOf(events, defs))
          log <- CommandLog.create(store, defs, MigrationRegistry.empty)
          together <- log.rebuild(txns, current)
          alone <- txns.traverse(txn => log.rebuild(List(txn), current))
        yield
          val expected = txns.inits.toList.reverse.zip(txns).map { (earlier, txn) =>
            (
              withoutEmpty(stateOf(earlier.flatten, defs).rows),
              withoutEmpty(stateOf((earlier :+ txn).flatten, defs).rows)
            )
          }
          assertEquals(
            txns.map(txn => together.find(_.events == txn).map(states)),
            expected.map(Some(_))
          )
          assertEquals(alone.map(_.map(states)), expected.map(List(_)))
      }.unsafeRunSync()
    }

  test("rebuild keeps the rows that did not change as the current state holds them"):
    withStore { store =>
      val commands = (1 to 3).toList.map(things)
      val current = stateOf(commands.flatten)
      val thing = EntityName("thing")
      for
        _ <- store.append(commands.flatten)
        log <- CommandLog.create(store, Map.empty, MigrationRegistry.empty)
        commits <- log.rebuild(List(commands(1)), current)
      yield
        val before = commits.head.before(thing)
        assertEquals(before.keySet, Set(Ref("thing-1")))
        assert(before(Ref("thing-1")) eq current.rows(thing)(Ref("thing-1")))
    }

  test("rebuild restores an effect that was refired before the command and changed after it"):
    withStore { store =>
      val effect = RefTo[TrackedEffect]("effect")
      val at = Instant.ofEpochMilli(1L)
      def envelope(id: String) = EventEnvelope(EventId(id), at, TxnId(id))
      def carrier(id: String) = Event.JobRequested(
        envelope(id),
        RefTo[TrackedJob](s"job-$id"),
        BuiltInJobTypes.EffectExecution,
        Json.obj("trackedEffectId" -> effect.asJson),
        Nil,
        runAt = at,
        groupKey = "",
        priority = 0,
        principal = JobPrincipal.anonymous
      )
      def refire(id: String) = Event.EffectReconciliationResolved(
        envelope(id),
        effect,
        EffectReconciliationResolution.Refire,
        "",
        RefTo[User]("alice"),
        at
      )
      val history = List[Event](
        Event.EffectRequested(
          envelope("1"),
          effect,
          "Notify",
          EffectDeliveryMode.AtMostOnce,
          None,
          Json.obj(),
          Nil,
          JobPrincipal.anonymous
        ),
        Event.EffectDispatchFailed(envelope("2"), effect, "", at),
        carrier("3"),
        Event.JobCancelled(envelope("4"), RefTo[TrackedJob]("job-3"), "", at),
        carrier("5"),
        refire("6")
      )
      val command = things(7)
      val events = history ++ command :+
        Event.EffectDispatchFailed(envelope("8"), effect, "again", at)
      for
        _ <- store.append(events)
        log <- CommandLog.create(store, Map.empty, MigrationRegistry.empty)
        commits <- log.rebuild(List(command), stateOf(events))
      yield
        val before = commits.head.before
        assertEquals(
          TrackedEffectCodec
            .decodeFromMap(before(MarcelEntity.of[TrackedEffect].name)(effect.toRef))
            .map(_.execution),
          Right(ExecutionLink.Queued(RefTo[TrackedJob]("job-5")))
        )
        assertEquals(withoutEmpty(before), Projection.projectAll(history, Map.empty))
    }

  test("rebuild takes the rows of an ephemeral entity from the log, not from the current state"):
    withStore { store =>
      val seat = EntityName("seat")
      val defs =
        Map[EntityName, EntityDef[?]](seat -> EntityDef[Json](seat, Map.empty, ephemeral = true))
      def seated(id: String, ref: String, row: Int) = Event.EntityCreated(
        EventEnvelope(EventId(id), Instant.ofEpochMilli(1L), TxnId(id)),
        seat,
        Ref(ref),
        Map("row" -> row.asJson),
        Version(1)
      )
      val earlier = things(1) ++ List(seated("a", "seat-1", 1), seated("b", "seat-2", 1))
      val command = things(2)
      val events = earlier ++ command :+ seated("c", "seat-2", 2)
      val logged = stateOf(events, defs)
      val unlogged = List("seat-1", "seat-2", "seat-3").map(Ref(_) -> Map("row" -> 3.asJson)).toMap
      for
        _ <- store.append(events)
        log <- CommandLog.create(store, defs, MigrationRegistry.empty)
        commits <- log.rebuild(
          List(command),
          logged.copy(rows = logged.rows.updated(seat, unlogged))
        )
      yield
        val before = commits.head.before
        assertEquals(
          before(seat).view.mapValues(_("row")).toMap,
          Map(Ref("seat-1") -> 1.asJson, Ref("seat-2") -> 1.asJson)
        )
        assertEquals(before, stateOf(earlier, defs).rows)
    }

  private def stateOf(
      events: List[Event],
      defs: Map[EntityName, EntityDef[?]] = Map.empty
  ): CommittedState =
    CommittedState.start(None).advance(Projection.projectAll(events, defs), events)

  /** `state` with its rows read from the entity tables, as in a runtime. */
  private def stored(
      store: EventStore,
      defs: Map[EntityName, EntityDef[?]],
      state: CommittedState
  ): IO[CommittedState] =
    val tables =
      EntityTables.of(defs.values.toList, Nil, InvariantSet.empty, Right(TestBuild("test")))
    fillTables(store.entityTables(tables), state)
      .as(state.copy(rows = StoredEntities(tables, store.tableReads).open()))

  private def states(commit: Commit): (RawDb, RawDb) =
    (withoutNulls(commit.before), withoutNulls(commit.after))

  // A row from its table has a null for each field without a value.
  private def withoutNulls(rows: RawDb): RawDb =
    withoutEmpty(rows).view.mapValues(_.view.mapValues(_.filterNot(_._2.isNull)).toMap).toMap

  private val rowTxnsGen: Gen[List[List[Event]]] =
    val changeGen: Gen[EventEnvelope => Event] =
      for
        entity <- Gen.oneOf("thing", "other").map(EntityName(_))
        ref <- Gen.choose(1, 4).map(n => Ref(s"ref-$n"))
        value <- Gen.choose(0, 9).map(Json.fromInt)
        change <- Gen.oneOf[EventEnvelope => Event](
          Event.EntityCreated(_, entity, ref, Map("a" -> value, "b" -> value), Version(1)),
          Event.FieldUpdated(_, entity, ref, Map("a" -> value), Version(1)),
          Event.EntityDeleted(_, entity, ref, Version(1))
        )
      yield change
    Gen
      .choose(1, 12)
      .flatMap(Gen.listOfN(_, Gen.choose(1, 3).flatMap(Gen.listOfN(_, changeGen))))
      .map {
        _.zipWithIndex.map { (changes, txn) =>
          changes.zipWithIndex.map((change, index) =>
            change(
              EventEnvelope(
                EventId(f"$txn%03d-$index"),
                Instant.ofEpochMilli(txn.toLong),
                TxnId(s"txn-$txn")
              )
            )
          )
        }
      }

  /** Command `n`, which creates one thing. */
  private def things(n: Int): List[Event] =
    def envelope(kind: Int) =
      EventEnvelope(EventId(f"$n%06d-$kind"), Instant.ofEpochMilli(n.toLong), TxnId(s"txn-$n"))
    List(
      Event.CommandInvoked(
        envelope(0),
        CommandName("create"),
        Map.empty,
        None,
        ClientReqId(s"req-$n")
      ),
      Event.EntityCreated(
        envelope(1),
        EntityName("thing"),
        Ref(s"thing-$n"),
        Map("name" -> Json.fromString(s"thing $n")),
        Version(1)
      )
    )

  private def withStore[A](test: EventStore => IO[A]): IO[A] =
    withStoreAt((store, _) => test(store))

  private def withStoreAt[A](test: (EventStore, Path) => IO[A]): IO[A] =
    IO.blocking(Files.createTempFile("command-log-spec-", ".db"))
      .flatMap(path => EventStore.open(path).use(test(_, path)))
