package marcel.test

import java.time.Instant

import io.circe.Encoder
import io.circe.syntax.*
import marcel.appaccess.{AppMembership, MembershipStatus, RemovedFrom}
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.evolution.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.sync.*
import marcel.values.*
import munit.ScalaCheckSuite
import org.scalacheck.{Gen, Test as ScalaCheckTest}
import org.scalacheck.Prop.forAll

/** A command's answer carries exactly the changes its caller may see, whatever the commit does to
  * rows, references, the caller's admission or the context their rules read.
  */
class CommandPatchVisibilitySpec extends ScalaCheckSuite:

  override def scalaCheckTestParameters: ScalaCheckTest.Parameters =
    super.scalaCheckTestParameters.withMinSuccessfulTests(2000)

  private case class Org(id: RefTo[Org], createdAt: Instant, updatedAt: Instant, isOpen: Boolean)
      extends Entity[Org] derives MarcelCodec, MarcelEntity

  private case class Project(
      id: RefTo[Project],
      createdAt: Instant,
      updatedAt: Instant,
      orgId: RefTo[Org],
      isPrivate: Boolean
  ) extends Entity[Project] derives MarcelCodec, MarcelEntity:
    def org(using db: TypedDb[Any]): Option[Org] = orgId.resolve

  private case class Task(
      id: RefTo[Task],
      createdAt: Instant,
      updatedAt: Instant,
      projectId: RefTo[Project]
  ) extends Entity[Task] derives MarcelCodec, MarcelEntity:
    def project(using db: TypedDb[Any]): Option[Project] = projectId.resolve

  @unbounded
  private case class Comment(
      id: RefTo[Comment],
      createdAt: Instant,
      updatedAt: Instant,
      projectId: RefTo[Project]
  ) extends Entity[Comment] derives MarcelCodec, MarcelEntity:
    def project(using db: TypedDb[Any]): Option[Project] = projectId.resolve

  private case class Secret(
      id: RefTo[Secret],
      createdAt: Instant,
      updatedAt: Instant,
      projectId: RefTo[Project]
  ) extends Entity[Secret] derives MarcelCodec, MarcelEntity:
    def project(using db: TypedDb[Any]): Option[Project] = projectId.resolve

  private type Schema = (
      orgs: Org,
      projects: Project,
      tasks: Task,
      comments: Comment,
      secrets: Secret
  )

  private val orgName = MarcelEntity.of[Org].name
  private val projectName = MarcelEntity.of[Project].name
  private val taskName = MarcelEntity.of[Task].name
  private val commentName = MarcelEntity.of[Comment].name
  private val secretName = MarcelEntity.of[Secret].name
  private val userName = MarcelEntity.of[User].name
  private val membershipName = MarcelEntity.of[AppMembership].name

  private val caller = RefTo[User]("caller")
  private val orgs = List("org-1", "org-2").map(RefTo[Org](_))
  private val projects = List("project-1", "project-2", "project-3").map(RefTo[Project](_))
  private val tasks = List("task-1", "task-2", "task-3", "task-4").map(RefTo[Task](_))
  private val comments = List("comment-1", "comment-2", "comment-3").map(RefTo[Comment](_))
  private val secrets = List("secret-1", "secret-2").map(RefTo[Secret](_))

  private val defs: Map[EntityName, EntityDef[?]] =
    Runtime.entityDefsByName(
      List(
        MarcelEntity.of[Org],
        MarcelEntity.of[Project],
        MarcelEntity.of[Task],
        MarcelEntity.of[Comment],
        MarcelEntity.of[Secret]
      )
    )

  /** The caller reads projects of open orgs, private ones only while `org-1` exists. */
  private final class Rules(onCheck: Ref => Unit) extends ReadPolicy[Schema]:
    type AuthContext = Boolean
    def buildAuthContext(actor: Option[User])(using db: TypedDb[Schema]): Boolean =
      actor.isDefined && db.view[Org].find(orgs.head).isDefined

    private val readableProject: ReadPredicate[Schema, Boolean, Project] =
      ReadPredicate
        .auth[Schema, Boolean, Project]((project, canReadPrivate) =>
          onCheck(project.id.toRef)
          canReadPrivate || !project.isPrivate
        )
        .and(
          ReadPredicate.viaRef[Schema, Boolean, Project, Org](_.orgId)(
            ReadPredicate.where(_.isOpen)
          )
        )

    def rules: ReadRules[Schema, Boolean] = ReadRules.exhaustive[Schema, Boolean](
      ReadRuleEntry.of[Schema, Boolean, Org](ReadRule.authenticated),
      ReadRuleEntry.of[Schema, Boolean, Project](ReadRule.fromPredicate(readableProject)),
      ReadRuleEntry.of[Schema, Boolean, Task](
        ReadRule.fromPredicate(
          ReadPredicate.viaRef[Schema, Boolean, Task, Project](_.projectId)(readableProject)
        )
      ),
      ReadRuleEntry.of[Schema, Boolean, Comment](
        ReadRule.fromPredicate(
          ReadPredicate.viaRef[Schema, Boolean, Comment, Project](_.projectId)(readableProject)
        )
      ),
      ReadRuleEntry.of[Schema, Boolean, Secret](ReadRule.hidden)
    )

  private val policy = Rules(_ => ())

  private val projection: AuthorizedProjection[Boolean] =
    new AuthorizedProjection(policy, defs, NoLiveQueries.evaluator, MigrationRegistry.empty)

  private def row[E: Encoder](entity: E): EntityInstance = entity.asJson.asObject.get.toMap

  private val epoch = Instant.EPOCH

  /** One row set to a value, or removed. */
  private type Change = (RowKey, Option[EntityInstance])

  private val orgChange: Gen[Change] =
    for id <- Gen.oneOf(orgs); isOpen <- Gen.oneOf(true, true, false); isKept <- keep
    yield RowKey(orgName, id.toRef) ->
      Option.when(isKept)(row(Org(id, epoch, epoch, isOpen)))
  private val projectChange: Gen[Change] =
    for
      id <- Gen.oneOf(projects)
      org <- Gen.oneOf(orgs)
      isPrivate <- Gen.oneOf(true, false)
      isKept <- keep
    yield RowKey(projectName, id.toRef) ->
      Option.when(isKept)(row(Project(id, epoch, epoch, org, isPrivate)))
  private val taskChange: Gen[Change] =
    for id <- Gen.oneOf(tasks); project <- Gen.oneOf(projects); isKept <- keep
    yield RowKey(taskName, id.toRef) -> Option.when(isKept)(row(Task(id, epoch, epoch, project)))
  private val commentChange: Gen[Change] =
    for id <- Gen.oneOf(comments); project <- Gen.oneOf(projects); isKept <- keep
    yield RowKey(commentName, id.toRef) ->
      Option.when(isKept)(row(Comment(id, epoch, epoch, project)))
  private val secretChange: Gen[Change] =
    for id <- Gen.oneOf(secrets); project <- Gen.oneOf(projects); isKept <- keep
    yield RowKey(secretName, id.toRef) ->
      Option.when(isKept)(row(Secret(id, epoch, epoch, project)))
  private def callerRow(isActive: Boolean): Change =
    RowKey(userName, caller.toRef) -> Some(
      row(User(caller, epoch, epoch, Email.unsafe("ada@x.com"), isActive, PermissionScopes.empty))
    )
  private def membershipRow(status: MembershipStatus): Change =
    val id = RefTo[AppMembership]("membership")
    RowKey(membershipName, id.toRef) ->
      Some(row(AppMembership(id, epoch, epoch, None, status, Some(caller))))
  private val callerChange: Gen[Change] = Gen.oneOf(true, true, false).map(callerRow)
  private val membershipChange: Gen[Change] =
    Gen
      .oneOf(
        MembershipStatus.Active,
        MembershipStatus.AwaitingApproval(epoch),
        MembershipStatus.Removed(RemovedFrom.Active)
      )
      .map(membershipRow)

  private def keep: Gen[Boolean] = Gen.frequency(4 -> true, 1 -> false)

  private val change: Gen[Change] = Gen.frequency(
    3 -> orgChange,
    4 -> projectChange,
    4 -> taskChange,
    4 -> commentChange,
    2 -> secretChange,
    1 -> callerChange,
    2 -> membershipChange
  )

  private def applied(rows: RawDb, changes: List[Change]): RawDb =
    changes.foldLeft(rows) { case (current, (key, value)) =>
      val entityRows = current.getOrElse(key.entity, Map.empty)
      current.updated(
        key.entity,
        value.fold(entityRows - key.ref)(entityRows.updated(key.ref, _))
      )
    }

  private val fullDb: RawDb =
    val everyRow: List[Change] =
      orgs.map(id =>
        RowKey(orgName, id.toRef) -> Some(row(Org(id, epoch, epoch, isOpen = true)))
      ) ++
        projects.zipWithIndex.map((id, index) =>
          RowKey(projectName, id.toRef) ->
            Some(row(Project(id, epoch, epoch, orgs(index % 2), isPrivate = index == 0)))
        ) ++
        tasks.zipWithIndex.map((id, index) =>
          RowKey(taskName, id.toRef) -> Some(row(Task(id, epoch, epoch, projects(index % 3))))
        ) ++
        comments.zipWithIndex.map((id, index) =>
          RowKey(commentName, id.toRef) -> Some(row(Comment(id, epoch, epoch, projects(index))))
        ) ++
        secrets.map(id =>
          RowKey(secretName, id.toRef) -> Some(row(Secret(id, epoch, epoch, projects.head)))
        ) ++
        List(callerRow(isActive = true), membershipRow(MembershipStatus.Active))
    applied(Map.empty, everyRow)

  private def rowsOf(db: RawDb): Map[RowKey, EntityInstance] =
    db.flatMap { case (entity, rows) =>
      rows.map { case (ref, value) => RowKey(entity, ref) -> value }
    }

  private def published(rows: RawDb, revision: Int): PublishedState =
    PublishedState(
      CommittedState(rows, EventId(s"cursor-$revision"), None),
      PublishedPosition(
        "runtime",
        Iterator.iterate(PublishedRevision.zero)(_.next).drop(revision).next()
      )
    )

  private val requestId = ClientReqId("request")

  private def envelope(id: String): EventEnvelope =
    EventEnvelope(EventId(id), epoch, TxnId("transaction"))

  /** The commit that turned `before` into `after`, with one event for each changed row. */
  private def commitOf(before: PublishedState, after: PublishedState): Commit =
    val old = rowsOf(before.rows)
    val now = rowsOf(after.rows)
    val rowEvents = (old.keySet ++ now.keySet).toList.flatMap { key =>
      val at = envelope(s"${key.entity.value}-${key.ref.value}")
      (old.get(key), now.get(key)) match
        case (None, Some(value)) =>
          Some(Event.EntityCreated(at, key.entity, key.ref, value, Version(1)))
        case (Some(_), None) => Some(Event.EntityDeleted(at, key.entity, key.ref, Version(2)))
        case (Some(was), Some(value)) if was != value =>
          Some(Event.FieldUpdated(at, key.entity, key.ref, value, Version(2)))
        case _ => None
    }
    val invoked = Event.CommandInvoked(
      envelope("command"),
      CommandName("change"),
      Map.empty,
      Some(caller),
      requestId
    )
    Commit
      .between(invoked :: rowEvents, before.state, after.state)
      .copy(publication = Some(PublicationSpan(before.position, after.position)))

  private case class History(before: PublishedState, after: PublishedState, later: PublishedState)

  private val history: Gen[History] =
    for
      setup <- Gen.choose(0, 6).flatMap(Gen.listOfN(_, change))
      command <- Gen.choose(0, 4).flatMap(Gen.listOfN(_, change))
      following <- Gen.choose(1, 3).flatMap(Gen.listOfN(_, change))
    yield
      val before = applied(fullDb, setup)
      val after = applied(before, command)
      History(published(before, 1), published(after, 2), published(applied(after, following), 3))

  private val actor: Gen[Option[RefTo[User]]] = Gen.frequency(5 -> Some(caller), 1 -> None)

  private def visibleRows(
      subject: Option[RefTo[User]],
      state: PublishedState
  ): Map[RowKey, EntityInstance] =
    rowsOf(policy.visibleDb(subject, state.db, defs))

  private def heldInFull(rows: Map[RowKey, EntityInstance]): Map[RowKey, EntityInstance] =
    rows.filterNot((key, _) => key.entity == commentName)

  /** The rows the command changed for the caller, kept while their rules still allow them. */
  private def expectedReceipt(
      history: History,
      subject: Option[RefTo[User]],
      current: PublishedState
  ): Map[RowKey, EntityInstance] =
    val before = visibleRows(subject, history.before)
    val readableNow = visibleRows(subject, current)
    visibleRows(subject, history.after).filter { case (key, value) =>
      val payload = Map(key.entity -> Map(key.ref -> value))
      !before.get(key).contains(value) && readableNow.contains(key) &&
      (key.entity != commentName || isTouched(history, key)) &&
      policy.filterReadableRows(subject, current.db, payload, defs) == payload
    }

  private def isTouched(history: History, key: RowKey): Boolean =
    rowsOf(history.before.rows).get(key) != rowsOf(history.after.rows).get(key)

  private def patched(
      rows: Map[RowKey, EntityInstance],
      patch: DbPatch
  ): Map[RowKey, EntityInstance] =
    val removed = patch.deletes.toList.flatMap((entity, refs) => refs.map(RowKey(entity, _)))
    (rows -- removed) ++ rowsOf(patch.upserts)

  property("a commit's patch turns what the caller saw into exactly what they may see now"):
    forAll(history, actor) { (history, subject) =>
      val patch =
        policy.patchForCommit(subject, commitOf(history.before, history.after), defs)
      val seenBefore = visibleRows(subject, history.before)
      val seenAfter = visibleRows(subject, history.after)
      assertEquals(patched(seenBefore, patch), seenAfter)
      // Naming a row the caller never saw would reveal that it exists.
      val deleted = patch.deletes.toList.flatMap((entity, refs) => refs.map(RowKey(entity, _)))
      assertEquals(deleted.toSet, seenBefore.keySet -- seenAfter.keySet)
      assertEquals(
        rowsOf(patch.upserts).toSet,
        seenAfter.toSet -- seenBefore.toSet
      )
    }

  /** The states one to six commits pass through, the starting one first. */
  private val timeline: Gen[List[PublishedState]] =
    Gen
      .choose(1, 6)
      .flatMap(Gen.listOfN(_, Gen.choose(0, 3)))
      .flatMap { sizes =>
        Gen.sequence[List[List[Change]], List[Change]](sizes.map(Gen.listOfN(_, change)))
      }
      .map(
        _.scanLeft(fullDb)(applied).zipWithIndex.map((rows, index) => published(rows, index + 1))
      )

  private def publicationOf(before: PublishedState, after: PublishedState): PublishedCommit =
    PublishedCommit(before.position, after.position, commitOf(before, after))

  property("a session that keeps no rows still turns every commit into exactly what changed"):
    forAll(timeline, actor) { (states, subject) =>
      val opened = SessionView.at(states.head, subject, policy, defs)
      val _ = states.zip(states.tail).foldLeft((opened, visibleRows(subject, states.head))) {
        case ((view, held), (before, after)) =>
          val (next, change) =
            view.advance(publicationOf(before, after), subject, policy, defs)
          val readable = visibleRows(subject, after)
          assertEquals(patched(held, change.patch), readable)
          assertEquals(change.gained, readable.keySet -- held.keySet)
          assertEquals(change.lost, held.keySet -- readable.keySet)
          assertEquals(next.published, after)
          assertEquals(next.viewer, policy.viewerRows(subject, after.db, defs).viewer)
          (next, readable)
      }
    }

  property("commits queued before a session's snapshot keep their patches and never move it back"):
    forAll(timeline, actor, Gen.choose(0, 6)) { (states, subject, opening) =>
      val openedAt = opening.min(states.size - 1)
      val snapshot = states(openedAt)
      val opened = SessionView.at(snapshot, subject, policy, defs)
      val publications = states.zip(states.tail).map(publicationOf)
      val (_, held) = publications.zipWithIndex.foldLeft(
        (opened, visibleRows(subject, snapshot))
      ) { case ((view, held), (publication, index)) =>
        val (next, change) = view.advance(publication, subject, policy, defs)
        assertEquals(change.patch, policy.patchForCommit(subject, publication.commit, defs))
        assertEquals(next.published, states((index + 1).max(openedAt)))
        assertEquals(
          rowsOf(next.rows.ofEntities(_ => true)),
          visibleRows(subject, next.published)
        )
        (next, patched(held, change.patch))
      }
      assertEquals(held, visibleRows(subject, states.last))
    }

  property("a viewer's rows answer every read as their whole visible db would"):
    forAll(history, actor, Gen.choose(1, 4)) { (history, subject, count) =>
      val state = history.after
      val readable = policy.viewerRows(subject, state.db, defs)
      val whole = policy.visibleDb(subject, state.db, defs)
      val wholeRows = rowsOf(whole)
      rowsOf(state.rows).keys.foreach { key =>
        assertEquals(readable.row(key), wholeRows.get(key))
        assertEquals(readable.contains(key), wholeRows.contains(key))
        assertEquals(readable.containsId(key.ref), wholeRows.keySet.exists(_.ref == key.ref))
      }
      val wanted = projects.head.asJson
      def isWanted(row: EntityInstance): Boolean = row.get("projectId").contains(wanted)
      defs.keys.foreach { entity =>
        val rows = whole.getOrElse(entity, Map.empty)
        assertEquals(readable.matching(entity, isWanted), rows.filter((_, row) => isWanted(row)))
        assertEquals(
          readable.first(entity, count)((ref, _) => ref.value)(using Ordering.String.reverse),
          rows.toList.sortBy((ref, _) => ref.value)(using Ordering.String.reverse).take(count)
        )
      }
      assertEquals(readable.ofEntities(_ == taskName), whole.filter((name, _) => name == taskName))
    }

  test("the first rows of an entity read one key per row and check none past the last one taken"):
    val checked = scala.collection.mutable.ListBuffer.empty[Ref]
    val counting = Rules(checked += _)
    val db = published(fullDb, 1).db
    val keyed = scala.collection.mutable.ListBuffer.empty[Ref]
    val taken = counting
      .viewerRows(Some(caller), db, defs)
      .first(projectName, 2) { (ref, _) =>
        keyed += ref
        ref.value
      }
    assertEquals(taken.map(_._1), projects.take(2).map(_.toRef))
    assertEquals(keyed.toList.sortBy(_.value), projects.map(_.toRef))
    assertEquals(checked.toList, projects.take(2).map(_.toRef))

  property(
    "a command's answer carries nothing its caller may not read now and its receipt misses nothing"
  ):
    val covers: Gen[Set[CoveringKey]] = Gen
      .someOf(
        CoveringKey.Row(commentName, comments.head.toRef),
        CoveringKey.ByRef(commentName, "projectId", projects.head.toRef),
        CoveringKey.Latest(commentName, 2),
        CoveringKey.History(commentName, comments.head.toRef)
      )
      .map(_.toSet)
    forAll(history, actor, covers, Gen.oneOf(true, false)) {
      (history, subject, desired, isOvertaken) =>
        val current = if isOvertaken then history.later else history.after
        val commit = commitOf(history.before, history.after)
        val response =
          projection.command(current, subject, commit, requestId, Nil, desired)
        val readable = visibleRows(subject, current)
        val sent = response.update match
          case AuthorizedUpdate.Delta(delta) => rowsOf(delta.patch.upserts)
          case AuthorizedUpdate.Snapshot(snapshot) => rowsOf(snapshot.rows)
        assertEquals(sent.toSet -- readable.toSet, Set.empty)
        assertEquals(
          rowsOf(response.receipt.patch.upserts),
          expectedReceipt(history, subject, current)
        )
    }

  property("a command's delta brings every collection the caller holds in full up to date"):
    forAll(history, actor) { (history, subject) =>
      val commit = commitOf(history.before, history.after)
      projection
        .command(history.after, subject, commit, requestId, Nil, Set.empty)
        .update match
        case AuthorizedUpdate.Delta(delta) =>
          assertEquals(
            heldInFull(patched(visibleRows(subject, history.before), delta.patch)),
            heldInFull(visibleRows(subject, history.after))
          )
          val context = policy.buildAuthContextFor(subject, history.after.db)
          assertEquals(
            delta.viewer,
            AuthorizedViewer.resolve(subject, history.after.db, context)
          )
        case other => fail(s"expected a delta, got $other")
    }

  property("a command's delta fills exactly the slices the caller asked for and their own rows"):
    val covers: Gen[Set[CoveringKey]] = Gen
      .someOf(
        CoveringKey.Row(commentName, comments.head.toRef),
        CoveringKey.ByRef(commentName, "projectId", projects.head.toRef)
      )
      .map(_.toSet)
    forAll(history, actor, covers) { (history, subject, desired) =>
      val before = visibleRows(subject, history.before)
      val after = visibleRows(subject, history.after)
      val commit = commitOf(history.before, history.after)
      projection
        .command(history.after, subject, commit, requestId, Nil, desired)
        .update match
        case AuthorizedUpdate.Delta(delta) =>
          val writtenComments = after.toSet.diff(before.toSet).collect {
            case (key, _) if key.entity == commentName && isTouched(history, key) => key
          }
          assertEquals(
            delta.supplements,
            CoverState(writtenComments.map(key => CoveringKey.Row(key.entity, key.ref)))
          )
          val sent = rowsOf(delta.patch.upserts).filter((key, _) => key.entity == commentName)
          val expected = after.filter { case (key, value) =>
            key.entity == commentName && !before.get(key).contains(value) &&
            (writtenComments.contains(key) || desired.exists {
              case CoveringKey.Row(_, ref) => ref == key.ref
              case CoveringKey.ByRef(_, field, ref) => value.get(field).contains(ref.value.asJson)
              case _ => false
            })
          }
          assertEquals(sent, expected)
        case other => fail(s"expected a delta, got $other")
    }

  property("a recovered receipt carries exactly the command's rows its caller may still read"):
    forAll(history, Gen.oneOf(true, false)) { (history, isRebuiltFromLog) =>
      val current = history.later
      val published = commitOf(history.before, history.after)
      val commit = if isRebuiltFromLog then published.copy(publication = None) else published
      val recovered = projection.recoveredReceipt(
        projection.baseline(current, Some(caller), Set.empty),
        caller,
        commit,
        requestId,
        Nil
      )
      assertEquals(
        rowsOf(recovered.receipt.patch.upserts),
        expectedReceipt(history, Some(caller), current)
      )
    }

  test("a commit checks only the rows it can change"):
    val checked = scala.collection.mutable.Set.empty[Ref]
    val counting = Rules(checked += _)
    val before = published(fullDb, 1)
    val renamed = projects(1)
    val changed: Change = RowKey(projectName, renamed.toRef) ->
      Some(row(Project(renamed, epoch, epoch, orgs(1), isPrivate = true)))
    val after = published(applied(fullDb, List(changed)), 2)
    val patch = counting.patchForCommit(
      Some(caller),
      commitOf(before, after),
      defs
    )
    assertEquals(checked.toSet, Set(renamed.toRef))
    assertEquals(patch.upserts.keySet, Set(projectName))
