package marcel.test

import java.time.Instant

import cats.effect.IO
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
import marcel.runtime.*
import marcel.runtime.store.EventStore
import marcel.write.Projection
import munit.{CatsEffectSuite, ScalaCheckSuite}
import org.scalacheck.Gen
import org.scalacheck.Prop.forAll

import java.nio.file.{Files, Path}
import java.sql.DriverManager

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

  test("a command lookup reads through indexes"):
    withStoreAt { (store, path) =>
      store.append(things(1)) *> IO.blocking {
        val connection = DriverManager.getConnection(s"jdbc:sqlite:$path")
        try
          val rows = connection
            .createStatement()
            .executeQuery(s"EXPLAIN QUERY PLAN ${EventStore.CommandRowsSql}")
          val details = List.newBuilder[String]
          while rows.next() do details += rows.getString("detail")
          val scans = details.result().filter(_.contains(" events "))
          assertEquals(scans.size, 2)
          assert(scans.exists(_.contains("idx_events_txn")), scans)
          assert(scans.exists(_.contains("idx_events_client_req_id")), scans)
        finally connection.close()
      }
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
            present(commit.before),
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

  property("rebuild gives the states of a whole replay when rows changed since, in any order"):
    forAll(rowTxnsGen) { txns =>
      withStore { store =>
        val events = txns.flatten
        for
          _ <- store.append(events)
          log <- CommandLog.create(store, Map.empty, MigrationRegistry.empty)
          together <- log.rebuild(txns, stateOf(events))
          alone <- txns.traverse(txn => log.rebuild(List(txn), stateOf(events)))
        yield
          val expected = txns.inits.toList.reverse.zip(txns).map { (earlier, txn) =>
            (
              present(stateOf(earlier.flatten).rows),
              present(stateOf((earlier :+ txn).flatten).rows)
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

  test("rebuild restores an effect refired after the command from the jobs requested for it"):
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
        refire("4")
      )
      val command = things(5)
      val events = history ++ command :+
        Event.EffectDispatchFailed(envelope("6"), effect, "again", at)
      for
        _ <- store.append(events)
        log <- CommandLog.create(store, Map.empty, MigrationRegistry.empty)
        commits <- log.rebuild(List(command), stateOf(events))
      yield
        val linked = Projection.projectAll(history, Map.empty)
        assertNotEquals(
          linked,
          Projection.projectAll(history.filterNot(_ == carrier("3")), Map.empty)
        )
        assertEquals(present(commits.head.before), linked)
    }

  test("rebuild takes the rows of an ephemeral entity from the log, not from the current state"):
    withStore { store =>
      val seat = EntityName("seat")
      val defs =
        Map[EntityName, EntityDef[?]](seat -> EntityDef[Json](seat, Map.empty, ephemeral = true))
      val commands = (1 to 3).toList.map(things)
      val current = stateOf(commands.flatten)
      val seated = current.copy(rows = current.rows.updated(seat, Map(Ref("seat-1") -> Map.empty)))
      for
        _ <- store.append(commands.flatten)
        log <- CommandLog.create(store, defs, MigrationRegistry.empty)
        commits <- log.rebuild(List(commands(1)), seated)
      yield assertEquals(present(commits.head.before), stateOf(commands.head).rows)
    }

  private def stateOf(events: List[Event]): CommittedState =
    CommittedState.start(None).advance(Projection.projectAll(events, Map.empty), events)

  private def states(commit: Commit): (RawDb, RawDb) =
    (present(commit.before), present(commit.after))

  // An entity that lost its last row still has an entry.
  private def present(rows: RawDb): RawDb = rows.filter(_._2.nonEmpty)

  /** Transactions that create, update and delete rows among a few refs. */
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
