package marcel.test

import java.nio.file.Files
import java.time.Instant

import scala.concurrent.duration.*

import cats.data.NonEmptyList
import cats.effect.std.Dispatcher
import cats.effect.{IO, Resource}
import cats.syntax.all.*
import io.circe.{Decoder, Encoder, Json}
import io.circe.parser.decode
import io.circe.syntax.*
import marcel.async.*
import marcel.core.*
import marcel.entity.*
import marcel.evolution.*
import marcel.jobs.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.runtime.store.{EventStore, EventStoreLog}
import marcel.sync.*
import marcel.values.*
import marcel.write.*
import marcel.sync.ClientSync.{Event as Input, Effect as SyncEffect, *}
import marcel.appaccess.{AppMembership, MembershipStatus}
import munit.CatsEffectSuite

class AuthorizedHistorySpec extends CatsEffectSuite:
  import AuthorizedHistorySpec.*

  override val munitIOTimeout: Duration = 60.seconds

  test("a client's held history equals a fresh read for its reader after every publication"):
    world.use { world =>
      val key: CoveringKey.History = CoveringKey.History(note.name, noteRef)
      val edited = List("created draft", "public -> edited")
      val defused = edited ++ List("edited -> boom", "boom -> fine")
      val late = defused :+ "fine -> late"
      val deletion = late :+ "deleted late"
      val steps = List(
        Step("created", List(invoked(1), created(1, noteRef, "draft")), List("created draft")),
        Step("secret version", List(retitled(2, "secret")), Nil),
        Step("public version", List(retitled(3, "public")), List("created draft")),
        Step("access lost", List(canManage(4, false)), Nil),
        Step("edited unseen", List(retitled(5, "edited")), Nil),
        Step("access regained", List(canManage(6, true)), edited),
        Step("folder unshared", List(shared(7, false)), Nil),
        Step("folder shared", List(shared(8, true)), edited),
        Step("job attempting", List(jobAttempted(9)), Nil),
        Step("job succeeded", List(jobSucceeded(10)), edited),
        Step("boom version", List(retitled(11, "boom")), edited :+ "edited -> boom"),
        Step("defused", List(retitled(12, "fine")), defused),
        Step("legacy reading lost", List(canReadLegacy(13, false)), List("failed")),
        Step("legacy reading regained", List(canReadLegacy(14, true)), defused),
        Step("edited by an earlier command", List(retitledByEarlierCommand(15, "late")), late),
        Step("unrelated entity", List(tagged(16)), late),
        Step("deleted", List(deleted(17)), deletion),
        Step("unrelated", List(invoked(18), created(18, otherRef, "other")), deletion)
      )
      for
        seed <- world.seed
        connected <- IO.blocking(Session.connect(seed, Some(user.id)))
        hydrated <- IO.blocking(connected.demand(key))
        absent = RecordHistory(note.name, noteRef, HistoryOutcome.Entries(Nil))
        _ = assertEquals(
          hydrated.received,
          List(
            SyncServerFrame.Hydration(
              PositionedHydration(seed.position, 1, Hydrated.History(absent))
            )
          )
        )
        _ = assertEquals(held(hydrated.client, key), Right(SliceOne.Absent))
        _ <- steps.foldLeftM((seed, hydrated)) { case ((published, session), step) =>
          for
            publication <- world.publish(published, step.events)
            advanced <- IO.blocking(session.publish(publication))
            next = PublishedState(publication.commit.afterState, publication.position)
            fresh <- IO.blocking(
              Either
                .catchNonFatal(
                  policy.visibleHistory(Some(user.id), next.db, note, RefTo[Json](noteRef.value))
                )
                .leftMap(_ => "failed")
            )
            reopened <- IO.blocking(
              projection.open(next, Some(user.id), SyncBootstrapRequest(Set(key), None, Set.empty))
            )
          yield
            val isChanged = fresh != held(session.client, key)
            assertEquals(described(fresh), step.expected, step.name)
            assertEquals(held(advanced.client, key), fresh, step.name)
            assertEquals(
              advanced.client.confirmed.map(_.rows.getOrElse(note.name, Map.empty)),
              Some(policy.visibleDb(Some(user.id), next.db, defs).getOrElse(note.name, Map.empty)),
              step.name
            )
            assertEquals(
              advanced.received.collect { case SyncServerFrame.Update(delta) =>
                delta.histories.nonEmpty
              },
              List(isChanged),
              step.name
            )
            reopened.bootstrap match
              case SyncBootstrap.FullSnapshot(snapshot) =>
                val clientRecords = advanced.client.histories
                  .get(key)
                  .toList
                  .map(positioned => RecordHistory(note.name, noteRef, positioned.outcome))
                assertEquals(snapshot.histories, clientRecords, step.name)
              case other => fail(s"${step.name}: expected a full snapshot, got $other")
            (next, advanced)
        }
      yield ()
    }

  test("a reader the rule refuses gets an empty history and a reused cache keeps the history"):
    world.use { world =>
      val key: CoveringKey.History = CoveringKey.History(note.name, noteRef)
      for
        seed <- world.seed
        publication <- world.publish(seed, List(invoked(1), created(1, noteRef, "draft")))
        published = PublishedState(publication.commit.afterState, publication.position)
        anonymous <- IO.blocking(
          projection.open(published, None, SyncBootstrapRequest(Set(key), None, Set.empty))
        )
        member <- IO.blocking(projection.baseline(published, Some(user.id), Set(key)))
        offer = CacheOffer(
          published.position,
          SyncIdentity.of(Some(user.id.value)),
          SyncSchema.hash(defs),
          CachedPrincipal.Admitted(user.id),
          member.covers
        )
        reused <- IO.blocking(
          projection
            .open(published, Some(user.id), SyncBootstrapRequest(Set(key), Some(offer), Set.empty))
        )
      yield
        anonymous.bootstrap match
          case SyncBootstrap.FullSnapshot(snapshot) =>
            assertEquals(
              snapshot.histories,
              List(RecordHistory(note.name, noteRef, HistoryOutcome.Entries(Nil)))
            )
          case other => fail(s"expected a full snapshot, got $other")
        reused.bootstrap match
          case SyncBootstrap.ReuseCache(_, _, _, _, _, _, histories, _) =>
            assertEquals(histories.map(_.key), List(key))
            assertEquals(
              histories.map(_.outcome).collect { case HistoryOutcome.Entries(rows) =>
                rows.map(_.origin)
              },
              List(List(ChangeOrigin.Command(CommandName("write"), Some(user.id))))
            )
          case other => fail(s"expected a reused cache, got $other")
    }

  test("an unreadable history fails alone, and only to a reader who sees its record"):
    world.use { world =>
      val readable: CoveringKey.History = CoveringKey.History(note.name, noteRef)
      val broken: CoveringKey.History = CoveringKey.History(note.name, brokenRef)
      val notesKey = LiveQueryKey.of(QueryName("notes"), Json.obj())
      val counting = new AuthorizedProjection(
        policy,
        defs,
        (_, _, db) => Right(Json.fromInt(db.rawDb.get(note.name).fold(0)(_.size))),
        MigrationRegistry.empty
      )
      def published(publication: PublishedCommit) =
        PublishedState(publication.commit.afterState, publication.position)
      def step(state: AuthorizedBaseline[Context], publication: PublishedCommit) =
        val input = AuthorizedSessionInput.Publication(publication)
        val next = counting.sessionStep(state, Some(user.id), input, None)
        val SyncServerFrame.Update(delta) = next.frames.head: @unchecked
        (next, delta)
      def notes(count: Int) =
        LiveQueryResults(Map(notesKey -> LiveQueryOutcome.Ready(count.asJson)))
      val request = SyncBootstrapRequest(Set(readable, broken), None, Set(notesKey))
      for
        seed <- world.seed
        first <- world.publish(
          seed,
          List(invoked(1), created(1, noteRef, "draft"), orphaned(1, brokenRef))
        )
        opened <- IO.blocking(counting.open(published(first), Some(user.id), request))
        anonymous <- IO.blocking(counting.open(published(first), None, request))
        second <- world.publish(published(first), List(invoked(2), created(2, otherRef, "other")))
        (added, addedDelta) <- IO.blocking(step(opened.baseline, second))
        third <- world.publish(published(second), List(retitled(3, "edited")))
        (edited, editedDelta) <- IO.blocking(step(added.state, third))
      yield
        val missing = EntityHistoryError.MissingOrigin(TxnId("txn-1"), CausationId("missing"))
        val failure = HistoryAnswerFailure.LogFailed(HistoryReadFailure.Corrupted(missing))
        assertEquals(opened.incidents, List(HistoryReadError(broken, failure)))
        assertEquals(anonymous.incidents, List(HistoryReadError(broken, failure)))
        val SyncBootstrap.FullSnapshot(hidden) = anonymous.bootstrap: @unchecked
        assertEquals(hidden.rows.getOrElse(note.name, Map.empty), Map.empty)
        assertEquals(
          hidden.histories.map(record => record.key -> record.outcome),
          List(readable -> HistoryOutcome.Entries(Nil), broken -> HistoryOutcome.Entries(Nil))
        )
        val SyncBootstrap.FullSnapshot(snapshot) = opened.bootstrap: @unchecked
        assertEquals(snapshot.rows(note.name).keySet, Set(noteRef, brokenRef))
        assertEquals(snapshot.liveResults, notes(2))
        assertEquals(
          snapshot.histories.map(record => record.key -> shown(record)),
          List(
            readable -> Right(List("created draft")),
            broken -> Left(UnavailableHistory.ServerFailed)
          )
        )
        assertEquals(added.incidents, Nil)
        assertEquals(addedDelta.patch.upserts(note.name).keySet, Set(otherRef))
        assertEquals(addedDelta.liveResults, notes(3))
        assertEquals(addedDelta.histories, Nil)
        assertEquals(edited.incidents, Nil)
        assertEquals(editedDelta.patch.upserts(note.name).keySet, Set(noteRef))
        assertEquals(
          editedDelta.histories.map(record => record.key -> shown(record)),
          List(readable -> Right(List("created draft", "draft -> edited")))
        )
    }

  test("a read rule that throws on an earlier version fails only that history"):
    world.use { world =>
      val readable: CoveringKey.History = CoveringKey.History(note.name, noteRef)
      val fragile: CoveringKey.History = CoveringKey.History(note.name, otherRef)
      def published(publication: PublishedCommit) =
        PublishedState(publication.commit.afterState, publication.position)
      for
        seed <- world.seed
        first <- world.publish(seed, List(invoked(1), created(1, noteRef, "draft")))
        second <- world.publish(published(first), List(invoked(2), created(2, otherRef, "boom")))
        third <- world.publish(published(second), List(renamed(3, otherRef, "fine")))
        fourth <- world.publish(published(third), List(canReadLegacy(4, false)))
        request = SyncBootstrapRequest(Set(readable, fragile), None, Set.empty)
        opened <- IO.blocking(projection.open(published(fourth), Some(user.id), request))
        fifth <- world.publish(published(fourth), List(retitled(5, "edited")))
        advanced <- IO.blocking(
          projection.sessionStep(
            opened.baseline,
            Some(user.id),
            AuthorizedSessionInput.Publication(fifth),
            None
          )
        )
      yield
        opened.incidents match
          case List(HistoryReadError(`fragile`, HistoryAnswerFailure.RuleFailed(cause))) =>
            assertEquals(cause.getMessage, "boom version")
          case other => fail(s"expected one rule failure, got $other")
        val SyncBootstrap.FullSnapshot(snapshot) = opened.bootstrap: @unchecked
        assertEquals(snapshot.rows(note.name).keySet, Set(noteRef, otherRef))
        assertEquals(
          snapshot.histories.map(record => record.key -> shown(record)),
          List(
            readable -> Right(List("created draft")),
            fragile -> Left(UnavailableHistory.ServerFailed)
          )
        )
        assertEquals(advanced.incidents, Nil)
        val SyncServerFrame.Update(delta) = advanced.frames.head: @unchecked
        assertEquals(delta.patch.upserts(note.name).keySet, Set(noteRef))
        assertEquals(
          delta.histories.map(record => record.key -> shown(record)),
          List(readable -> Right(List("created draft", "draft -> edited")))
        )
    }

  test("an unreadable history is read again on the next publication"):
    world.use { world =>
      val key: CoveringKey.History = CoveringKey.History(note.name, noteRef)
      var failures = 1
      val flaky = new CommittedLog:
        def history[E](entityDef: EntityDef[E], ref: RefTo[E], upTo: EventId)(using
            HasHistory[E]
        ): Either[HistoryReadFailure, List[HistoryEntry[E]]] =
          if failures > 0 then
            failures -= 1
            Left(HistoryReadFailure.Unreadable(IllegalStateException("database is locked")))
          else world.log.history(entityDef, ref, upTo)
      def flakyCommit(publication: PublishedCommit) =
        publication.copy(commit = publication.commit.copy(log = Some(flaky)))
      def published(publication: PublishedCommit) =
        PublishedState(publication.commit.afterState, publication.position)
      for
        seed <- world.seed
        first <- world.publish(seed, List(invoked(1), created(1, noteRef, "draft")))
        request = SyncBootstrapRequest(Set(key), None, Set.empty)
        opened <- IO.blocking(
          projection.open(published(flakyCommit(first)), Some(user.id), request)
        )
        second <- world.publish(published(first), List(invoked(2), created(2, otherRef, "other")))
        advanced <- IO.blocking(
          projection.sessionStep(
            opened.baseline,
            Some(user.id),
            AuthorizedSessionInput.Publication(flakyCommit(second)),
            None
          )
        )
      yield
        opened.incidents match
          case List(
                HistoryReadError(
                  `key`,
                  HistoryAnswerFailure.LogFailed(HistoryReadFailure.Unreadable(_))
                )
              ) =>
            ()
          case other => fail(s"expected one unreadable history, got $other")
        assertEquals(advanced.incidents, Nil)
        val SyncServerFrame.Update(delta) = advanced.frames.head: @unchecked
        assertEquals(
          delta.histories.map(record => record.key -> shown(record)),
          List(key -> Right(List("created draft")))
        )
    }

  test("a history key hydrates only for a durable entity, and a system record's unread"):
    val live = EntityDef[Json](
      EntityName("live"),
      Map("title" -> FieldDef.Str(required = true)),
      ephemeral = true
    )
    val users = MarcelEntity.of[User]
    val wider = new AuthorizedProjection(
      policy,
      defs ++ Map(live.name -> live, users.name -> users),
      NoLiveQueries.evaluator,
      MigrationRegistry.empty
    )
    val unread = new CommittedLog:
      def history[E](entityDef: EntityDef[E], ref: RefTo[E], upTo: EventId)(using
          HasHistory[E]
      ): Either[HistoryReadFailure, List[HistoryEntry[E]]] =
        throw AssertionError(s"read the history of ${entityDef.name.value}")
    val published = PublishedState(
      CommittedState(Map.empty, EventId("cursor"), Some(unread)),
      PublishedPosition("runtime", PublishedRevision.zero)
    )
    val initial = wider.baseline(published, Some(user.id), Set.empty)
    for key <- List(
        CoveringKey.History(EntityName("unknown"), noteRef),
        CoveringKey.History(live.name, noteRef)
      )
    do assertEquals(wider.hydrate(initial, 1, key), (initial, None))
    val userKey: CoveringKey.History = CoveringKey.History(users.name, user.id.toRef)
    val (next, hydration) = wider.hydrate(initial, 2, userKey)
    val hidden = RecordHistory(users.name, user.id.toRef, HistoryOutcome.Entries(Nil))
    assertEquals(
      hydration,
      Some(PositionedHydration(published.position, 2, Hydrated.History(hidden)))
    )
    assertEquals(next.histories, Map(userKey -> HeldHistory.Hidden))

  test("readableHistory keeps the entries whose every version its viewer may see"):
    val draft = Json.fromFields(noteData("draft"))
    val secret = Json.fromFields(noteData("secret"))
    def entry(index: Int, change: EntityChange[Json]) = HistoryEntry(
      EventId(s"event-$index"),
      TxnId(s"txn-$index"),
      Instant.EPOCH,
      ChangeOrigin.DirectAppend,
      change,
      Nil
    )
    val created = entry(1, EntityChange.Created(draft))
    val hidden = entry(2, EntityChange.Updated(draft, secret))
    val shown = entry(3, EntityChange.Updated(secret, draft))
    val db =
      CommittedState(Projection.projectFrom(Map.empty, seeded, defs), EventId("event-3"), None).db
    def readable(context: Context, history: List[HistoryEntry[Json]]) =
      policy.readableHistory(AuthorizedViewer.Admitted(user, context), db, note, history)
    assertEquals(readable(Context(true, true), List(created, hidden, shown)), List(created))
    assertEquals(readable(Context(true, true), List(created, hidden)), Nil)
    assertEquals(readable(Context(false, true), List(created)), Nil)
    assertEquals(readable(Context(true, true), Nil), Nil)

object AuthorizedHistorySpec:
  final case class Context(canManage: Boolean, canReadLegacy: Boolean)
  given Encoder.AsObject[Context] = Encoder.AsObject.derived
  given Decoder[Context] = Decoder.derived

  final case class Step(name: String, events: List[Event], expected: List[String])

  val note: EntityDef[Json] = EntityDef[Json](
    EntityName("note"),
    Map(
      "title" -> FieldDef.Str(required = true),
      "folderId" -> FieldDef.Str(required = true),
      "jobId" -> FieldDef.Str(required = true)
    )
  )
  val facts: EntityDef[Json] = EntityDef[Json](
    EntityName("facts"),
    Map(
      "canManage" -> FieldDef.Bool(required = true),
      "canReadLegacy" -> FieldDef.Bool(required = true)
    )
  )
  val folder: EntityDef[Json] =
    EntityDef[Json](EntityName("folder"), Map("isShared" -> FieldDef.Bool(required = true)))
  val tag: EntityDef[Json] =
    EntityDef[Json](EntityName("tag"), Map("label" -> FieldDef.Str(required = true)))
  val defs: Map[EntityName, EntityDef[?]] =
    Runtime.entityDefsByName(List(note, facts, folder, tag))
  val noteRef: Ref = Ref("note-1")
  val otherRef: Ref = Ref("note-2")
  val brokenRef: Ref = Ref("note-9")
  val factRef: Ref = Ref("fact-1")
  val folderRef: Ref = Ref("folder-1")
  val jobId: RefTo[TrackedJob] = RefTo[TrackedJob]("job-1")
  val user: User = User(
    RefTo[User]("user-1"),
    Instant.EPOCH,
    Instant.EPOCH,
    Email.unsafe("ada@example.com"),
    true,
    PermissionScopes.empty
  )
  private val membership = AppMembership(
    RefTo[AppMembership]("member-1"),
    Instant.EPOCH,
    Instant.EPOCH,
    None,
    MembershipStatus.Active,
    Some(user.id)
  )

  val policy: ReadPolicy.Aux[Any, Context] = new ReadPolicy[Any]:
    type AuthContext = Context
    def buildAuthContext(actor: Option[User])(using db: TypedDb[Any]): Context =
      def fact(name: String) =
        db.rawDb.get(facts.name).flatMap(_.get(factRef)).flatMap(_.get(name)).contains(Json.True)
      Context(actor.isDefined && fact("canManage"), fact("canReadLegacy"))
    def rules: ReadRules[Any, Context] = ReadRules.unsafePartial(
      ReadRuleEntry(
        note,
        ReadRule.fromPredicate(
          ReadPredicate
            .auth[Any, Context, Json] { (row, context) =>
              val title = row.hcursor.get[String]("title").toOption
              if title.contains("boom") && !context.canReadLegacy then
                throw IllegalStateException("boom version")
              context.canManage && !title.contains("secret")
            }
            .and(via("folderId", folder, ReadPredicate.auth((folder, _) => isShared(folder))))
            .and(
              via("jobId", MarcelEntity.of[TrackedJob], ReadPredicate.auth((job, _) => isIdle(job)))
            )
        )
      ),
      ReadRuleEntry(facts, ReadRule.hidden[Any, Context, Json]),
      ReadRuleEntry(folder, ReadRule.hidden[Any, Context, Json]),
      ReadRuleEntry(tag, ReadRule.hidden[Any, Context, Json])
    )

  private def via[B](
      field: String,
      target: EntityDef[B],
      inner: ReadPredicate[Any, Context, B]
  ): ReadPredicate[Any, Context, Json] = ReadPredicate.ViaRef(
    field,
    row => row.hcursor.get[String](field).toOption.toList.map(Ref(_)),
    target,
    inner,
    ReadPredicate.RefArity.Required
  )
  private def isShared(folder: Json): Boolean =
    folder.hcursor.get[Boolean]("isShared").contains(true)
  private def isIdle(job: TrackedJob): Boolean = job.status match
    case JobStatus.Attempting(_, _) => false
    case _ => true
  val projection =
    new AuthorizedProjection(policy, defs, NoLiveQueries.evaluator, MigrationRegistry.empty)

  private def envelope(step: Int, index: Int, isCommand: Boolean = false): EventEnvelope =
    EventEnvelope(
      EventId(s"event-$step-$index"),
      Instant.ofEpochMilli(1_800_000_000_000L + step * 1000L),
      TxnId(s"txn-$step"),
      Option.when(isCommand)(CausationId(s"event-$step-0"))
    )

  def invoked(step: Int): Event = Event.CommandInvoked(
    envelope(step, 0),
    CommandName("write"),
    Map.empty,
    Some(user.id),
    ClientReqId(s"request-$step")
  )

  def created(step: Int, ref: Ref, title: String): Event = Event.EntityCreated(
    envelope(step, 1, isCommand = true),
    note.name,
    ref,
    noteData(title),
    Version(1)
  )

  private def noteData(title: String): Map[String, Json] = Map(
    "title" -> Json.fromString(title),
    "folderId" -> Json.fromString(folderRef.value),
    "jobId" -> Json.fromString(jobId.value)
  )

  def renamed(step: Int, ref: Ref, title: String): Event =
    Event.FieldUpdated(envelope(step, 1), note.name, ref, noteData(title), Version(1))

  def retitled(step: Int, title: String): Event = renamed(step, noteRef, title)

  def retitledByEarlierCommand(step: Int, title: String): Event = Event.FieldUpdated(
    envelope(step, 1).copy(causation = Some(CausationId("event-1-0"))),
    note.name,
    noteRef,
    noteData(title),
    Version(1)
  )

  def shared(step: Int, isShared: Boolean): Event = Event.FieldUpdated(
    envelope(step, 1),
    folder.name,
    folderRef,
    Map("isShared" -> Json.fromBoolean(isShared)),
    Version(1)
  )

  def jobAttempted(step: Int): Event =
    val at = envelope(step, 1)
    Event.JobAttempted(at, jobId, 1, None, at.t, None)

  def jobSucceeded(step: Int): Event =
    val at = envelope(step, 1)
    Event.JobSucceeded(at, jobId, 1, at.t)

  def tagged(step: Int): Event = Event.EntityCreated(
    envelope(step, 1),
    tag.name,
    Ref("tag-1"),
    Map("label" -> Json.fromString("urgent")),
    Version(1)
  )

  def canManage(step: Int, isPermitted: Boolean): Event = Event.FieldUpdated(
    envelope(step, 1),
    facts.name,
    factRef,
    Map("canManage" -> Json.fromBoolean(isPermitted)),
    Version(1)
  )

  def canReadLegacy(step: Int, isPermitted: Boolean): Event = Event.FieldUpdated(
    envelope(step, 1),
    facts.name,
    factRef,
    Map("canReadLegacy" -> Json.fromBoolean(isPermitted)),
    Version(1)
  )

  def deleted(step: Int): Event =
    Event.EntityDeleted(envelope(step, 1), note.name, noteRef, Version(1))

  def orphaned(step: Int, ref: Ref): Event = Event.EntityCreated(
    envelope(step, 2).copy(causation = Some(CausationId("missing"))),
    note.name,
    ref,
    noteData("orphaned"),
    Version(1)
  )

  def held(
      client: State[Context],
      key: CoveringKey.History
  ): Either[String, SliceOne[NonEmptyList[HistoryEntry[Json]]]] =
    client.histories
      .get(key)
      .fold(Right(SliceOne.Pending))(_.outcome.read(note).leftMap(_ => "failed"))

  def shown(record: RecordHistory): Either[UnavailableHistory, List[String]] =
    record.outcome.read(note).map(history => described(Right(history)))

  def described(history: Either[String, SliceOne[NonEmptyList[HistoryEntry[Json]]]]): List[String] =
    def title(version: Json) = version.hcursor.get[String]("title").getOrElse("?")
    history match
      case Left(failure) => List(failure)
      case Right(SliceOne.Found(entries)) =>
        entries.toList.map(_.change match
          case EntityChange.Created(after) => s"created ${title(after)}"
          case EntityChange.Updated(before, after) => s"${title(before)} -> ${title(after)}"
          case EntityChange.Deleted(before) => s"deleted ${title(before)}")
      case Right(SliceOne.Absent) => Nil
      case Right(SliceOne.Pending) => List("pending")

  val seeded: List[Event] = List(
    Event.EntityCreated(
      envelope(0, 0),
      facts.name,
      factRef,
      Map("canManage" -> Json.True, "canReadLegacy" -> Json.True),
      Version(1)
    ),
    Event.EntityCreated(
      envelope(0, 1),
      folder.name,
      folderRef,
      Map("isShared" -> Json.True),
      Version(1)
    ),
    Event.JobRequested(
      envelope(0, 2),
      jobId,
      "index",
      Json.obj(),
      Nil,
      Instant.EPOCH,
      "",
      0,
      JobPrincipal.unprivilegedSystem
    )
  )

  final class World(store: EventStore, val log: CommittedLog):
    private val base: RawDb = Map(
      MarcelEntity.of[User].name -> Map(user.id.toRef -> user.asJson.asObject.get.toMap),
      MarcelEntity.of[AppMembership].name -> Map(
        membership.id.toRef -> membership.asJson.asObject.get.toMap
      )
    )

    def seed: IO[PublishedState] =
      store
        .append(seeded)
        .as(
          PublishedState(
            CommittedState(
              Projection.projectFrom(base, seeded, defs),
              seeded.last.envelope.id,
              Some(log)
            ),
            PublishedPosition("runtime", PublishedRevision.zero)
          )
        )

    def publish(published: PublishedState, events: List[Event]): IO[PublishedCommit] =
      store.append(events).as {
        val after = PublishedState(
          CommittedState(
            Projection.projectFrom(published.rows, events, defs),
            events.last.envelope.id,
            Some(log)
          ),
          published.position.copy(revision = published.position.revision.next)
        )
        PublishedCommit(
          published.position,
          after.position,
          Commit
            .between(events, published.state, after.state)
            .copy(publication = Some(PublicationSpan(published.position, after.position)))
        )
      }

  val world: Resource[IO, World] =
    for
      path <- Resource.eval(IO(Files.createTempFile("authorized-history-", ".db")))
      store <- EventStore.open(path)
      dispatcher <- Dispatcher.parallel[IO]
    yield World(store, new EventStoreLog(store, MigrationRegistry.empty, dispatcher))

  // Run session steps in IO.blocking; history reads block.
  final case class Session(
      client: State[Context],
      server: AuthorizedBaseline[Context],
      subject: Option[RefTo[User]],
      received: List[SyncServerFrame[Context]]
  ):
    def demand(key: CoveringKey): Session = run(Input.Demand(Set(key)))

    def publish(publication: PublishedCommit): Session =
      val step = projection.sessionStep(
        server,
        subject,
        AuthorizedSessionInput.Publication(publication),
        None
      )
      deliver(copy(server = step.state, received = Nil), step.frames)

    private def run(input: Input[Context]): Session =
      val result = ClientSync.transition(client, client.session, input)
      result.effects.foldLeft(copy(client = result.state, received = Nil))(_.serve(_))

    private def serve(effect: SyncEffect): Session = effect match
      case SyncEffect.Subscribe(_, generation, cover) =>
        val step = projection.sessionStep(
          server,
          subject,
          AuthorizedSessionInput.Subscribe(generation.value, cover),
          None
        )
        deliver(copy(server = step.state), step.frames)
      case other => throw IllegalStateException(s"unexpected effect $other")

    private def deliver(session: Session, frames: List[SyncServerFrame[Context]]): Session =
      frames.foldLeft(session) { (current, frame) =>
        val crossed =
          decode[SyncServerFrame[Context]](frame.asJson.noSpaces).fold(throw _, identity)
        val input = crossed match
          case SyncServerFrame.Update(delta) => Input.Delta(attempt, delta)
          case SyncServerFrame.Hydration(value) => Input.Hydration(attempt, value)
          case other => throw IllegalStateException(s"unexpected frame $other")
        val next = current.run(input)
        next.copy(received = current.received ++ (crossed :: next.received))
      }

  object Session:
    def connect(published: PublishedState, subject: Option[RefTo[User]]): Session =
      val identity = SyncIdentity.of(subject.map(_.value))
      val opened = ClientSync.transition(
        State.empty[Context](identity),
        SessionGeneration(0),
        Input.SocketOpened(attempt)
      )
      val request = opened.effects.collectFirst { case SyncEffect.Bootstrap(_, covers, watched) =>
        SyncBootstrapRequest(covers, None, watched)
      }.get
      val step = projection.openSession(published, subject, request, None)
      val snapshot = step.frames.collectFirst {
        case SyncServerFrame.Bootstrap(SyncBootstrap.FullSnapshot(snapshot)) => snapshot
      }.get
      val ready = ClientSync.transition(
        opened.state,
        opened.state.session,
        Input.Snapshot(RecoverySource.Bootstrap(attempt), snapshot)
      )
      assert(ready.effects.isEmpty, ready.effects)
      Session(ready.state, step.state, subject, Nil)

  private val attempt = SocketAttempt(1)
