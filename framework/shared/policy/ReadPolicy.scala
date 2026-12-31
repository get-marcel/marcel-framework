package marcel.policy

import marcel.codec.MarcelCodec
import marcel.core.{
  AppCodeFailure,
  ClientReqId,
  Commit,
  DbRows,
  EntityDef,
  EntityInstance,
  EntityName,
  Event,
  EventId,
  RawDb,
  Ref,
  RefTo
}
import marcel.entity.{RowReader, User}
import marcel.macros.ReadRulesMacro
import marcel.read.{
  CommittedState,
  EntityChange,
  EntityRows,
  HasHistory,
  HistoryEntry,
  SliceOne,
  TypedDb
}
import marcel.forms.FormPath
import marcel.sync.AuthorizedViewer
import marcel.write.Projection

import cats.data.NonEmptyList
import io.circe.Json
import marcel.appaccess.AdmittedUsers

final case class RowKey(entity: EntityName, ref: Ref)

final case class DbPatch(
    baseCursor: EventId,
    cursor: EventId,
    upserts: DbRows,
    deletes: Map[EntityName, Set[Ref]],
    clientReqIds: List[ClientReqId] = Nil
) derives MarcelCodec:
  def isEmpty: Boolean =
    upserts.forall(_._2.isEmpty) && deletes.forall(_._2.isEmpty) && clientReqIds.isEmpty

object DbPatch:
  def empty(cursor: EventId, clientReqIds: List[ClientReqId] = Nil): DbPatch =
    DbPatch(
      baseCursor = cursor,
      cursor = cursor,
      upserts = Map.empty,
      deletes = Map.empty,
      clientReqIds = clientReqIds
    )

  def applyTo(db: RawDb, patch: DbPatch): RawDb =
    val afterDeletes = patch.deletes.foldLeft(db) { case (acc, (entity, refs)) =>
      acc.get(entity) match
        case None => acc
        case Some(rows) =>
          val nextRows = rows -- refs
          if nextRows.isEmpty then acc - entity else acc.updated(entity, nextRows)
    }
    patch.upserts.foldLeft(afterDeletes) { case (acc, (entity, rows)) =>
      val merged = acc.getOrElse(entity, Map.empty) ++ rows
      acc.updated(entity, merged)
    }

/** What one commit changed for one viewer; `rows` are theirs after it. */
private[marcel] final case class ViewerChange[+A](
    rows: ViewerRows[A],
    patch: DbPatch,
    gained: Set[RowKey]
):
  def viewer: AuthorizedViewer[A] = rows.viewer

  def lost: Set[RowKey] =
    patch.deletes.toSet.flatMap((entity, refs) => refs.map(RowKey(entity, _)))

/** Leads from changed rows of `target` to the rows of `source` that point at them. `field` names
  * the one field `refsOf` reads, when it is known.
  */
final class DependencyHop[X] private[marcel] (
    private[marcel] val source: EntityDef[X],
    private[marcel] val field: Option[String],
    private[marcel] val refsOf: X => Iterable[Ref],
    private[marcel] val target: EntityName
):
  private[marcel] def affectedSourceRefs(
      targetRefs: Set[Ref],
      before: RawDb,
      after: RawDb
  ): Set[Ref] =
    DependencyPath.refsPointingAt(targetRefs, before, after, source, field, refsOf)

/** A (possibly multi-hop) invalidation edge: "rows of the rule's entity whose visibility may change
  * when rows of `target` change". Single-hop (`task.projectId -> project`) is the common case;
  * nested `viaRef` predicates contribute longer paths too (`task -> project -> org`), evaluated by
  * walking the hops in reverse from the touched target refs back to source-entity refs. The walk
  * over-approximates (it scans before ∪ after rows of each intermediate entity), which is safe:
  * candidates are fully re-evaluated by the rule afterwards.
  *
  * `headField` names the one field `headRefsOf` reads, when it is known.
  */
final class DependencyPath[A] private[marcel] (
    private[marcel] val headField: Option[String],
    private[marcel] val headRefsOf: A => Iterable[Ref],
    private[marcel] val headTarget: EntityName,
    private[marcel] val tail: List[DependencyHop[?]]
):
  /** The entity whose touched refs trigger this path — the far end of the chain. */
  def target: EntityName = tail.lastOption.map(_.target).getOrElse(headTarget)

  private[marcel] def entities: Set[EntityName] = tail.map(_.target).toSet + headTarget

  private[marcel] def affectedSourceRefs(
      touched: Map[EntityName, Set[Ref]],
      before: RawDb,
      after: RawDb,
      source: EntityDef[A]
  ): Set[Ref] =
    val initial = touched.getOrElse(target, Set.empty)
    if initial.isEmpty then Set.empty
    else
      // Walk tail hops from the far end back to the head's target entity…
      val headTargetRefs = tail.reverse.foldLeft(initial) { (refs, hop) =>
        hop.affectedSourceRefs(refs, before, after)
      }
      // …then the head hop lands on the rule's own entity.
      DependencyPath.refsPointingAt(headTargetRefs, before, after, source, headField, headRefsOf)

object DependencyPath:
  /** Single-hop path: the rule's entity holds a ref field pointing straight at `targetName`. */
  def direct[A](targetName: EntityName, refsOf: A => Iterable[Ref]): DependencyPath[A] =
    new DependencyPath(None, refsOf, targetName, Nil)

  /** The refs of the `source` rows that point at one of `targetRefs` after the change, or that did
    * so before it and are gone.
    */
  private[marcel] def refsPointingAt[X](
      targetRefs: Set[Ref],
      before: RawDb,
      after: RawDb,
      source: EntityDef[X],
      field: Option[String],
      refsOf: X => Iterable[Ref]
  ): Set[Ref] =
    val beforeRows = before.getOrElse(source.name, Map.empty[Ref, EntityInstance])
    val afterRows = after.getOrElse(source.name, Map.empty[Ref, EntityInstance])
    def pointsAtTarget(row: EntityInstance): Boolean =
      source.decoder.decodeJson(Json.fromFields(row)).exists(refsOf(_).exists(targetRefs.contains))
    def matching(rows: Map[Ref, EntityInstance]): Set[Ref] = field.filter(source.isReference) match
      case Some(field) => EntityRows.referencing(rows, field, targetRefs).map(_._1).toSet
      case None => rows.iterator.collect { case (ref, row) if pointsAtTarget(row) => ref }.toSet
    if targetRefs.isEmpty then Set.empty
    else
      val kept = matching(afterRows)
      if beforeRows eq afterRows then kept
      else kept ++ (matching(beforeRows) -- kept).filterNot(afterRows.contains)

final class ReadRule[S, AuthContext, A] private[marcel] (
    private val accessWith: TargetVerdicts => AccessRule[S, AuthContext, A, Any],
    val dependencies: List[DependencyPath[A]],
    val dependsOnAuthContext: Boolean,
    /** One-line human description for the boot-time effective-visibility report and
      * `/__marcel/schema`. Predicate-built rules render their AST; framework presets carry their
      * name; opaque rules say so out loud.
      */
    val rendered: String
):
  val access: AccessRule[S, AuthContext, A, Any] =
    val reachability = accessWith(TargetVerdicts())
    new AccessRule(
      // Its callers may keep the rule, so no verdict outlives one check.
      (row, ctx) => accessWith(TargetVerdicts()).check(row, ctx),
      reachability.anonReachable,
      reachability.authReachable
    )

  val allows: (A, AccessCtx[S, AuthContext]) => Boolean = access.allows

  /** `allows`, for a caller that checks many rows of one state. */
  private[marcel] def allowsWith(
      row: A,
      ctx: AccessCtx[S, AuthContext],
      verdicts: TargetVerdicts
  ): Boolean = accessWith(verdicts).allows(row, ctx)

  def and(other: ReadRule[S, AuthContext, A]): ReadRule[S, AuthContext, A] =
    new ReadRule(
      verdicts => accessWith(verdicts).and(other.accessWith(verdicts)),
      dependencies ++ other.dependencies,
      dependsOnAuthContext || other.dependsOnAuthContext,
      s"$rendered AND ${other.rendered}"
    )

  def or(other: ReadRule[S, AuthContext, A]): ReadRule[S, AuthContext, A] =
    new ReadRule(
      verdicts => accessWith(verdicts).or(other.accessWith(verdicts)),
      dependencies ++ other.dependencies,
      dependsOnAuthContext || other.dependsOnAuthContext,
      s"($rendered OR ${other.rendered})"
    )

  def invalidatedBy[B](
      refOf: A => RefTo[B]
  )(using target: EntityDef[B]): ReadRule[S, AuthContext, A] =
    invalidatedByRefs(row => List(refOf(row).toRef))

  def invalidatedByOptional[B](
      refOf: A => Option[RefTo[B]]
  )(using target: EntityDef[B]): ReadRule[S, AuthContext, A] =
    invalidatedByRefs(row => refOf(row).toList.map(_.toRef))

  def invalidatedByRefs[B](
      refsOf: A => Iterable[Ref]
  )(using target: EntityDef[B]): ReadRule[S, AuthContext, A] =
    new ReadRule(
      accessWith,
      dependencies :+ DependencyPath.direct[A](target.name, refsOf),
      dependsOnAuthContext,
      rendered
    )

/** Explicit invalidation declaration for `ReadRule.unsafeOpaque`. The opaque lambda is a black box,
  * so the framework cannot derive which other rows it reads — the author must say so, and saying
  * "none" is an explicit [[Invalidation.selfRowOnly]], never an omission.
  */
final class Invalidation[A] private (private[marcel] val paths: List[DependencyPath[A]]):
  def and(other: Invalidation[A]): Invalidation[A] =
    new Invalidation(paths ++ other.paths)

object Invalidation:
  /** The lambda reads no rows other than the one being checked (and the AuthContext/actor). */
  def selfRowOnly[A]: Invalidation[A] = new Invalidation(Nil)

  /** The lambda reads the row referenced by this required ref field. */
  def byRef[A, B](refOf: A => RefTo[B])(using target: EntityDef[B]): Invalidation[A] =
    new Invalidation(List(DependencyPath.direct(target.name, a => List(refOf(a).toRef))))

  /** The lambda reads the row referenced by this optional ref field. */
  def byOptionalRef[A, B](refOf: A => Option[RefTo[B]])(using
      target: EntityDef[B]
  ): Invalidation[A] =
    new Invalidation(List(DependencyPath.direct(target.name, a => refOf(a).toList.map(_.toRef))))

  /** The lambda reads rows of `B` referenced by these refs. */
  def byRefs[A, B](refsOf: A => Iterable[Ref])(using target: EntityDef[B]): Invalidation[A] =
    new Invalidation(List(DependencyPath.direct(target.name, refsOf)))

object ReadRule:
  def fromAccess[S, AuthContext, A](
      access: AccessRule[S, AuthContext, A, Any],
      dependencies: List[DependencyPath[A]] = Nil,
      dependsOnAuthContext: Boolean = true,
      rendered: String = "opaque access rule"
  ): ReadRule[S, AuthContext, A] =
    new ReadRule(_ => access, dependencies, dependsOnAuthContext, rendered)

  /** UNSAFE — full-power escape hatch for visibility logic the `ReadPredicate` AST cannot express.
    * The lambda may read anything (including `ctx.db`), which means *you* now own the staleness
    * class the AST kills: every cross-row read must be declared in `invalidation`, or live WS
    * connections silently keep stale rows when the rows you read change. There is no overload
    * without the declaration — asserting "this lambda reads no other rows" is an explicit
    * `Invalidation.selfRowOnly`. Prefer `ReadPredicate` (auth facts go in AuthContext, row joins go
    * through viaRef); reach for this only when neither channel fits.
    *
    * An open session never remembers a verdict. When one turns false with no commit (the lambda
    * reads the clock) or through a read `invalidation` omits, the row stays on the open page, and
    * no later commit removes it, not even the one that deletes it.
    */
  def unsafeOpaque[S, AuthContext, A](
      invalidation: Invalidation[A],
      dependsOnAuthContext: Boolean
  )(
      f: (A, AccessCtx[S, AuthContext]) => Boolean
  ): ReadRule[S, AuthContext, A] =
    val invalidationDesc =
      if invalidation.paths.isEmpty then "self-row only"
      else s"invalidated by: ${invalidation.paths.map(_.target.value).distinct.mkString(", ")}"
    fromAccess(
      AccessRule.when(f),
      invalidation.paths,
      dependsOnAuthContext,
      rendered = s"UNSAFE OPAQUE ($invalidationDesc)"
    )

  /** Compile a `ReadPredicate` down to the runtime rule shape: structural evaluation as the access
    * check, invalidation edges collected from every `viaRef` node (nested hops included),
    * `dependsOnAuthContext` inferred from the presence of `auth(...)` nodes.
    */
  def fromPredicate[S, AuthContext, A](
      pred: ReadPredicate[S, AuthContext, A]
  ): ReadRule[S, AuthContext, A] =
    new ReadRule(
      verdicts => AccessRule.when(ReadPredicate.eval(pred, _, _, verdicts)),
      ReadPredicate.dependencies(pred),
      ReadPredicate.usesAuth(pred),
      ReadPredicate.render(pred)
    )

  def public[S, AuthContext, A]: ReadRule[S, AuthContext, A] =
    fromAccess(AccessRule.public, Nil, dependsOnAuthContext = false, rendered = "public")

  def hidden[S, AuthContext, A]: ReadRule[S, AuthContext, A] =
    fromAccess(AccessRule.deny(), Nil, dependsOnAuthContext = false, rendered = "hidden")

  // Both verdicts are fixed for a given actor (logged-in? / actor.id == row.userOf?) and never read
  // the precomputed AuthContext, so they don't need re-evaluation when only the AuthContext changes.
  def authenticated[S, AuthContext, A]: ReadRule[S, AuthContext, A] =
    fromAccess(
      AccessRule.authenticated,
      Nil,
      dependsOnAuthContext = false,
      rendered = "authenticated"
    )

  inline def sameUser[S, AuthContext, A](
      inline userOf: A => RefTo[User]
  ): ReadRule[S, AuthContext, A] =
    fromAccess(
      AccessRule.sameUser(userOf),
      Nil,
      dependsOnAuthContext = false,
      rendered = s"sameUser(${FormPath.select(userOf).name})"
    )

final case class ReadRuleEntry[S, AuthContext, A](
    entity: EntityDef[A],
    rule: ReadRule[S, AuthContext, A]
):
  def entityName: EntityName = entity.name

  def allowsJson(row: EntityInstance, ctx: AccessCtx[S, AuthContext]): Boolean =
    allowsJson(row, ctx, TargetVerdicts())

  private[marcel] def allowsJson(
      row: EntityInstance,
      ctx: AccessCtx[S, AuthContext],
      verdicts: TargetVerdicts
  ): Boolean =
    AppCodeFailure.contained(
      entity.decoder.decodeJson(Json.fromFields(row)).exists(rule.allowsWith(_, ctx, verdicts))
    )

  def affectedByDependencies(
      touched: Map[EntityName, Set[Ref]],
      before: RawDb,
      after: RawDb
  ): Set[RowKey] =
    rule.dependencies
      .flatMap(_.affectedSourceRefs(touched, before, after, entity))
      .map(RowKey(entity.name, _))
      .toSet

object ReadRuleEntry:
  def of[S, AuthContext, A](rule: ReadRule[S, AuthContext, A])(using
      entity: EntityDef[A]
  ): ReadRuleEntry[S, AuthContext, A] =
    ReadRuleEntry(entity, rule)

  def of[S, AuthContext, A](access: AccessRule[S, AuthContext, A, Any])(using
      entity: EntityDef[A]
  ): ReadRuleEntry[S, AuthContext, A] =
    ReadRuleEntry(entity, ReadRule.fromAccess(access))

  def of[S, AuthContext, A](predicate: ReadPredicate[S, AuthContext, A])(using
      entity: EntityDef[A]
  ): ReadRuleEntry[S, AuthContext, A] =
    ReadRuleEntry(entity, ReadRule.fromPredicate(predicate))

final case class ReadRules[S, AuthContext] private[marcel] (
    entries: List[ReadRuleEntry[S, AuthContext, ?]],
    allowUnlisted: Boolean
):
  private val byName: Map[EntityName, ReadRuleEntry[S, AuthContext, ?]] =
    entries.map(e => e.entityName -> e).toMap

  def entry(entity: EntityName): Option[ReadRuleEntry[S, AuthContext, ?]] =
    byName.get(entity)

  /** One-line effective-visibility description for the entity — the rule's `rendered` text, or the
    * fail-open/fail-closed verdict for unlisted entities. Feeds the boot report and
    * `/__marcel/schema`.
    */
  def describeVisibility(entity: EntityName): String =
    byName.get(entity) match
      case Some(e) => e.rule.rendered
      case None =>
        if allowUnlisted then "VISIBLE TO EVERYONE (unlisted, fail-open policy)"
        else "hidden (unlisted)"

  def visible(
      entity: EntityName,
      row: EntityInstance,
      ctx: AccessCtx[S, AuthContext],
      defs: Map[EntityName, EntityDef[?]]
  ): Boolean =
    visible(entity, row, ctx, defs, TargetVerdicts())

  private[marcel] def visible(
      entity: EntityName,
      row: EntityInstance,
      ctx: AccessCtx[S, AuthContext],
      defs: Map[EntityName, EntityDef[?]],
      verdicts: TargetVerdicts
  ): Boolean =
    defs.get(entity) match
      case Some(ed) if ed.system => false
      case None => allowUnlisted
      case Some(_) =>
        byName.get(entity) match
          case Some(e) => e.allowsJson(row, ctx, verdicts)
          case None => allowUnlisted

  private[marcel] def isVisibleAs[A](
      entityDef: EntityDef[A],
      value: A,
      ctx: AccessCtx[S, AuthContext]
  ): Boolean =
    !entityDef.system && byName.get(entityDef.name).fold(allowUnlisted) { entry =>
      entry.asInstanceOf[ReadRuleEntry[S, AuthContext, A]].rule.allows(value, ctx)
    }

object ReadRules:
  inline def exhaustive[S, AuthContext](
      inline entries: ReadRuleEntry[S, AuthContext, ?]*
  ): ReadRules[S, AuthContext] =
    ${ ReadRulesMacro.exhaustiveImpl[S, AuthContext]('entries) }

  /** UNSAFE — skips the compile-time exhaustiveness check. Entities without an entry are hidden
    * (fail-closed), but nothing warns when a newly-added entity silently disappears from every
    * client. Legitimate uses: the verified output of `ReadRules.exhaustive` (the macro emits this
    * after proving coverage) and framework test fixtures. App code declares
    * `ReadRules.exhaustive(...)`.
    */
  def unsafePartial[S, AuthContext](
      entries: ReadRuleEntry[S, AuthContext, ?]*
  ): ReadRules[S, AuthContext] =
    ReadRules(entries.toList, allowUnlisted = false)

  /** UNSAFE — FAIL-OPEN. Every row of every entity without an explicit entry is visible to every
    * viewer, anonymous included, and entities added later are exposed automatically. There is no
    * compile-time exhaustiveness check. Never the right choice for an app with any non-public data;
    * declare `ReadRules.exhaustive(...)` and mark genuinely public entities with `ReadRule.public`.
    * The runtime logs a loud warning at boot when this is active.
    */
  def unsafeAllowAll[S, AuthContext]: ReadRules[S, AuthContext] =
    ReadRules(Nil, allowUnlisted = true)

trait ReadPolicy[S]:
  type AuthContext

  def buildAuthContext(actor: Option[User])(using db: TypedDb[S]): AuthContext
  def rules: ReadRules[S, AuthContext]

  final def buildAuthContextFor(actor: Option[RefTo[User]], db: TypedDb[Any]): AuthContext =
    buildAuthContextForAdmitted(actorUser(actor, db.as[S]), db)

  final def buildAuthContextForAdmitted(admitted: Option[User], db: TypedDb[Any]): AuthContext =
    AppCodeFailure.contained(buildAuthContext(admitted)(using db.as[S]))

  final def visibleDb(
      actor: Option[RefTo[User]],
      db: TypedDb[Any],
      defs: Map[EntityName, EntityDef[?]]
  ): RawDb =
    viewerRows(actor, db, defs).ofEntities(_ => true)

  /** Tells whether `actor` may read a row of `db`, given their context there. */
  private[marcel] final def rowReader(
      actor: Option[User],
      db: TypedDb[Any],
      authContext: AuthContext
  ): RowReader =
    new RowReader:
      private lazy val readRules = currentRules
      def canRead[E](entityDef: EntityDef[E], row: E): Boolean =
        readRules.isVisibleAs(entityDef, row, AccessCtx(actor, db.as[S], authContext))

  /** The rows of `db` that `actor` may read there. */
  private[marcel] final def viewerRows(
      actor: Option[RefTo[User]],
      db: TypedDb[Any],
      defs: Map[EntityName, EntityDef[?]]
  ): ViewerRows[AuthContext] =
    rowsReadableBy(accessAt(actor, db), defs)

  private def rowsReadableBy(
      access: AccessCtx[S, AuthContext],
      defs: Map[EntityName, EntityDef[?]]
  ): ViewerRows[AuthContext] =
    ViewerRows(access.db.rawDb, AuthorizedViewer.of(access.actor, access.authContext)) { () =>
      // An app may build its rules anew on each call, and sessions keep ViewerRows.
      val (readRules, verdicts) = (currentRules, TargetVerdicts())
      readRules.visible(_, _, access, defs, verdicts)
    }

  /** Filters supplied row payloads using admission, context, and dependencies from currentDb. */
  private[marcel] final def filterReadableRows(
      actor: Option[RefTo[User]],
      currentDb: TypedDb[Any],
      rows: DbRows,
      defs: Map[EntityName, EntityDef[?]]
  ): DbRows =
    val reading = viewerRows(actor, currentDb, defs).reading
    rows.flatMap { case (entity, candidates) =>
      val readable = candidates.filter((_, row) => reading.isReadable(entity, row))
      Option.when(readable.nonEmpty)(entity -> readable)
    }

  /** The keys whose current row in `db` the actor may see, given their context there. */
  private[marcel] final def visibleKeys(
      actor: Option[RefTo[User]],
      db: TypedDb[Any],
      authContext: AuthContext,
      keys: Set[RowKey],
      defs: Map[EntityName, EntityDef[?]]
  ): Set[RowKey] =
    val typedDb = db.as[S]
    val access = AccessCtx(actorUser(actor, typedDb), typedDb, authContext)
    val reading = rowsReadableBy(access, defs).reading
    keys.filter(reading.row(_).isDefined)

  /** `ref`'s history at `db` as `actor` may see it there. `Pending` passes through. Otherwise
    * `Absent` unless the read rule allows the last version (the current row, or the row as
    * deleted); then only the entries whose every version it allows, `Absent` if none remain.
    */
  private[marcel] final def visibleHistory[E](
      actor: Option[RefTo[User]],
      db: TypedDb[Any],
      entityDef: EntityDef[E],
      ref: RefTo[E]
  )(using HasHistory[E]): SliceOne[NonEmptyList[HistoryEntry[E]]] =
    db.view(using entityDef).history(ref) match
      case SliceOne.Found(history) =>
        NonEmptyList
          .fromList(readableEntries(accessAt(actor, db), entityDef, history.toList))
          .fold(SliceOne.Absent)(SliceOne.Found(_))
      case other => other

  private[marcel] final def readableHistory[E](
      viewer: AuthorizedViewer[AuthContext],
      db: TypedDb[Any],
      entityDef: EntityDef[E],
      history: List[HistoryEntry[E]]
  ): List[HistoryEntry[E]] =
    readableEntries(AccessCtx(viewer.actor, db.as[S], viewer.authContext), entityDef, history)

  private def readableEntries[E](
      access: AccessCtx[S, AuthContext],
      entityDef: EntityDef[E],
      history: List[HistoryEntry[E]]
  ): List[HistoryEntry[E]] =
    def isAllowed(version: E): Boolean = currentRules.isVisibleAs(entityDef, version, access)
    def versions(change: EntityChange[E]): NonEmptyList[E] = change match
      case EntityChange.Created(after) => NonEmptyList.one(after)
      case EntityChange.Updated(before, after) => NonEmptyList.of(before, after)
      case EntityChange.Deleted(before) => NonEmptyList.one(before)
    if history.lastOption.exists(entry => isAllowed(versions(entry.change).last)) then
      history.filter(entry => versions(entry.change).forall(isAllowed))
    else Nil

  /** Whether `commit` can change which of a record's unchanged versions one unchanged viewer may
    * see: `entity`'s read rule depends on rows of an entity `commit` touched.
    */
  private[marcel] final def canChangeHistoryVisibility(
      entity: EntityName,
      commit: Commit
  ): Boolean =
    val touched = touchedRefs(commit.events).keySet
    currentRules.entry(entity).exists(_.rule.dependencies.exists(_.entities.exists(touched)))

  /** Stateless catch-up patch for `GET /__marcel/db?since=<cursor>`: rows the `tail` of events may
    * have affected, classified against ONLY the current state — visible now → upsert, not visible
    * now → delete.
    *
    * `@unbounded` entities: UPSERTS are stripped (the server can't know which slices this client
    * covers over HTTP, and shipping every touched row of a busy feed would grow the client cache
    * without bound — covered slices are refreshed by the WS re-subscription that follows every
    * reconnect and cursor gap), but DELETES still flow: a hydration frame only carries upserts, so
    * the catch-up delete is the one signal that evicts a slice row removed while offline.
    *
    * PRECONDITION (caller-enforced; see the server's auth-stability check): the viewer's auth facts
    * did not change across the tail, and no migration ran. When either may have happened, serve a
    * full snapshot instead — authContext-sensitive rows can flip visibility without being touched,
    * and schema evolutions reshape rows invisibly to touched-ref analysis.
    */
  private[marcel] final def catchUpPatch(
      actor: Option[RefTo[User]],
      state: CommittedState,
      tail: List[Event],
      baseCursor: EventId,
      defs: Map[EntityName, EntityDef[?]]
  ): DbPatch =
    val current = state.rows
    val touched = touchedRefs(tail)
    val candidates = candidateRows(touched, current, current, defs)
    val reading = viewerRows(actor, state.db, defs).reading
    def isUnbounded(entity: EntityName): Boolean = defs.get(entity).exists(_.unbounded)

    var upserts: DbRows = Map.empty
    var deletes = Map.empty[EntityName, Set[Ref]]
    candidates.foreach { key =>
      reading.row(key) match
        case Some(row) =>
          if !isUnbounded(key.entity) then upserts = addUpsert(upserts, key.entity, key.ref, row)
        case None =>
          deletes = addDelete(deletes, key.entity, key.ref)
    }
    DbPatch(baseCursor, state.cursor, upserts, deletes, clientReqIdsFrom(tail))

  /** What `commit` changes in the rows `actor` sees. */
  final def patchForCommit(
      actor: Option[RefTo[User]],
      commit: Commit,
      defs: Map[EntityName, EntityDef[?]]
  ): DbPatch =
    viewerChange(actor, viewerRows(actor, commit.beforeDb, defs), commit, defs).patch

  /** A commit that does not start at `held` is compared with its own start. */
  private[marcel] final def viewerChange(
      actor: Option[RefTo[User]],
      held: ViewerRows[AuthContext],
      commit: Commit,
      defs: Map[EntityName, EntityDef[?]]
  ): ViewerChange[AuthContext] =
    val rowsBefore =
      if held.committed eq commit.before then held
      else viewerRows(actor, commit.beforeDb, defs)
    val rowsAfter = viewerRows(actor, commit.afterDb, defs)
    val candidates = candidateRows(touchedRefs(commit.events), commit.before, commit.after, defs)
    val (readingBefore, readingAfter) = (rowsBefore.reading, rowsAfter.reading)
    // The commit left these rows alone, so one read serves both sides.
    val recheckedRows =
      for
        entity <- entitiesToRecheck(
          rowsBefore.viewer,
          rowsAfter.viewer,
          commit.after,
          defs
        ).iterator
        (ref, row) <- commit.after.getOrElse(entity, Map.empty).iterator
        key = RowKey(entity, ref)
        if !candidates.contains(key)
      yield (
        key,
        Option.when(readingBefore.isReadable(entity, row))(row),
        Option.when(readingAfter.isReadable(entity, row))(row)
      )
    val changed =
      (candidates.iterator.map(key => (key, readingBefore.row(key), readingAfter.row(key))) ++
        recheckedRows).filter((_, before, after) => before != after).toList
    val upserts = changed
      .collect { case (key, _, Some(row)) => key -> row }
      .groupMap((key, _) => key.entity)((key, row) => key.ref -> row)
      .map((entity, rows) => entity -> rows.toMap)
    val deletes = changed
      .collect { case (key, Some(_), None) => key }
      .groupMap(_.entity)(_.ref)
      .map((entity, refs) => entity -> refs.toSet)
    ViewerChange(
      rowsAfter,
      DbPatch(commit.baseCursor, commit.cursor, upserts, deletes, clientReqIdsFrom(commit.events)),
      gained = changed.collect { case (key, None, Some(_)) => key }.toSet
    )

  private def entitiesToRecheck(
      before: AuthorizedViewer[AuthContext],
      after: AuthorizedViewer[AuthContext],
      rows: RawDb,
      defs: Map[EntityName, EntityDef[?]]
  ): Set[EntityName] =
    val entities =
      if after.actor != before.actor then rows.keySet
      else if after.authContext != before.authContext then
        currentRules.entries.filter(_.rule.dependsOnAuthContext).map(_.entityName).toSet
      else Set.empty
    entities.filter(defs.get(_).forall(!_.system))

  private def candidateRows(
      touched: Map[EntityName, Set[Ref]],
      before: RawDb,
      after: RawDb,
      defs: Map[EntityName, EntityDef[?]]
  ): Set[RowKey] =
    val direct = touched.toList.flatMap { case (entity, refs) =>
      refs.map(RowKey(entity, _))
    }.toSet

    val dependencyCandidates =
      AppCodeFailure.contained(
        rules.entries.flatMap(_.affectedByDependencies(touched, before, after)).toSet
      )

    (direct ++ dependencyCandidates).filter { key =>
      defs.get(key.entity).forall(!_.system)
    }

  private def touchedRefs(events: List[Event]): Map[EntityName, Set[Ref]] =
    events.flatMap(Projection.changedRows).groupMapReduce(_.entity)(row => Set(row.ref))(_ ++ _)

  private def clientReqIdsFrom(events: List[Event]): List[ClientReqId] =
    events.collect {
      case ev: Event.CommandInvoked => ev.clientReqId
      case ev: Event.CommandRejected => ev.clientReqId
    }.distinct

  private def addUpsert(
      acc: DbRows,
      entity: EntityName,
      ref: Ref,
      row: EntityInstance
  ): DbRows =
    acc.updated(entity, acc.getOrElse(entity, Map.empty).updated(ref, row))

  private def addDelete(
      acc: Map[EntityName, Set[Ref]],
      entity: EntityName,
      ref: Ref
  ): Map[EntityName, Set[Ref]] =
    acc.updated(entity, acc.getOrElse(entity, Set.empty) + ref)

  private def actorUser(actor: Option[RefTo[User]], db: TypedDb[S]): Option[User] =
    actor.flatMap(AdmittedUsers.find(_)(using db))

  private def currentRules: ReadRules[S, AuthContext] = AppCodeFailure.contained(rules)

  private def accessAt(actor: Option[RefTo[User]], db: TypedDb[Any]): AccessCtx[S, AuthContext] =
    val typedDb = db.as[S]
    val admitted = actorUser(actor, typedDb)
    AccessCtx(admitted, typedDb, buildAuthContextForAdmitted(admitted, db))

object ReadPolicy:
  type Aux[S, AuthContext0] = ReadPolicy[S] { type AuthContext = AuthContext0 }

  val denyAll: ReadPolicy.Aux[Any, Unit] =
    new ReadPolicy[Any]:
      type AuthContext = Unit
      def buildAuthContext(actor: Option[User])(using db: TypedDb[Any]): Unit = ()
      def rules: ReadRules[Any, Unit] = ReadRules.unsafePartial[Any, Unit]()

  /** UNSAFE — FAIL-OPEN. Streams every row of every non-system entity to every viewer, anonymous
    * included. Exists for framework test fixtures and throwaway local experiments only; an app
    * implements `ReadPolicy` with `ReadRules.exhaustive(...)`. The runtime logs a loud warning at
    * boot when an app runs with this.
    */
  val unsafeUnfiltered: ReadPolicy.Aux[Any, Unit] =
    new ReadPolicy[Any]:
      type AuthContext = Unit
      def buildAuthContext(actor: Option[User])(using db: TypedDb[Any]): Unit = ()
      def rules: ReadRules[Any, Unit] = ReadRules.unsafeAllowAll[Any, Unit]
