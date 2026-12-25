package marcel.policy

import marcel.codec.MarcelCodec
import marcel.core.{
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
import marcel.entity.User
import marcel.macros.ReadRulesMacro
import marcel.read.{CommittedState, EntityChange, HasHistory, HistoryEntry, SliceOne, TypedDb}
import marcel.forms.FormPath
import marcel.sync.AuthorizedViewer
import marcel.write.Projection

import cats.data.NonEmptyList
import io.circe.Json
import marcel.appaccess.AdmittedUsers

final case class RowKey(entity: EntityName, ref: Ref)

final case class VisibleState(rows: Map[RowKey, EntityInstance]):
  def toRawDb: RawDb =
    rows.toList
      .groupMap(_._1.entity) { case (key, row) => key.ref -> row }
      .view
      .mapValues(_.toMap)
      .toMap

object VisibleState:
  val empty: VisibleState = VisibleState(Map.empty)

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

final class ReadDependency[A](
    val target: EntityName,
    refsOf: A => Iterable[Ref]
):
  def affectedSourceRefs(
      targetRefs: Set[Ref],
      beforeRows: Map[Ref, EntityInstance],
      afterRows: Map[Ref, EntityInstance],
      decoder: io.circe.Decoder[A]
  ): Set[Ref] =
    DependencyPath.matchingRefs(targetRefs, beforeRows, afterRows, decoder, refsOf)

/** One reverse-walk step of a `DependencyPath` beyond the first: rows of `source` whose `refsOf`
  * points at an affected ref of the next entity in the path promote their own refs into the
  * affected set. Carries its own `EntityDef` because intermediate entities are not the rule's
  * entity — the walk needs their decoder to read the ref field.
  */
final class DependencyHop[X] private[marcel] (
    private[marcel] val source: EntityDef[X],
    private[marcel] val refsOf: X => Iterable[Ref],
    private[marcel] val target: EntityName
):
  private[marcel] def affectedSourceRefs(
      targetRefs: Set[Ref],
      before: RawDb,
      after: RawDb
  ): Set[Ref] =
    DependencyPath.matchingRefs(
      targetRefs,
      before.getOrElse(source.name, Map.empty),
      after.getOrElse(source.name, Map.empty),
      source.decoder,
      refsOf
    )

/** A (possibly multi-hop) invalidation edge: "rows of the rule's entity whose visibility may change
  * when rows of `target` change". Single-hop (`task.projectId -> project`) is the common case;
  * nested `viaRef` predicates contribute longer paths too (`task -> project -> org`), evaluated by
  * walking the hops in reverse from the touched target refs back to source-entity refs. The walk
  * over-approximates (it scans before ∪ after rows of each intermediate entity), which is safe:
  * candidates are fully re-evaluated by the rule afterwards.
  */
final class DependencyPath[A] private[marcel] (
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
      DependencyPath.matchingRefs(
        headTargetRefs,
        before.getOrElse(source.name, Map.empty),
        after.getOrElse(source.name, Map.empty),
        source.decoder,
        headRefsOf
      )

object DependencyPath:
  /** Single-hop path: the rule's entity holds a ref field pointing straight at `targetName`. */
  def direct[A](targetName: EntityName, refsOf: A => Iterable[Ref]): DependencyPath[A] =
    new DependencyPath(refsOf, targetName, Nil)

  private[marcel] def matchingRefs[X](
      targetRefs: Set[Ref],
      beforeRows: Map[Ref, EntityInstance],
      afterRows: Map[Ref, EntityInstance],
      decoder: io.circe.Decoder[X],
      refsOf: X => Iterable[Ref]
  ): Set[Ref] =
    if targetRefs.isEmpty then Set.empty
    else
      (beforeRows.keySet ++ afterRows.keySet).filter { sourceRef =>
        val rowOpt = afterRows.get(sourceRef).orElse(beforeRows.get(sourceRef))
        rowOpt.exists { row =>
          decoder.decodeJson(Json.fromFields(row)).toOption.exists { decoded =>
            refsOf(decoded).exists(targetRefs.contains)
          }
        }
      }.toSet

final class ReadRule[S, AuthContext, A] private[marcel] (
    val access: AccessRule[S, AuthContext, A, Any],
    val dependencies: List[DependencyPath[A]],
    val dependsOnAuthContext: Boolean,
    /** One-line human description for the boot-time effective-visibility report and
      * `/__marcel/schema`. Predicate-built rules render their AST; framework presets carry their
      * name; opaque rules say so out loud.
      */
    val rendered: String = "opaque access rule"
):
  val allows: (A, AccessCtx[S, AuthContext]) => Boolean = access.allows

  def and(other: ReadRule[S, AuthContext, A]): ReadRule[S, AuthContext, A] =
    new ReadRule(
      access.and(other.access),
      dependencies ++ other.dependencies,
      dependsOnAuthContext || other.dependsOnAuthContext,
      s"$rendered AND ${other.rendered}"
    )

  def or(other: ReadRule[S, AuthContext, A]): ReadRule[S, AuthContext, A] =
    new ReadRule(
      access.or(other.access),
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
    ReadRule.fromAccess(
      access,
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
    new ReadRule(access, dependencies, dependsOnAuthContext, rendered)

  /** UNSAFE — full-power escape hatch for visibility logic the `ReadPredicate` AST cannot express.
    * The lambda may read anything (including `ctx.db`), which means *you* now own the staleness
    * class the AST kills: every cross-row read must be declared in `invalidation`, or live WS
    * connections silently keep stale rows when the rows you read change. There is no overload
    * without the declaration — asserting "this lambda reads no other rows" is an explicit
    * `Invalidation.selfRowOnly`. Prefer `ReadPredicate` (auth facts go in AuthContext, row joins go
    * through viaRef); reach for this only when neither channel fits.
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
    new ReadRule(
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
      AccessRule.when((row, ctx) => ReadPredicate.eval(pred, row, ctx)),
      ReadPredicate.dependencies(pred),
      ReadPredicate.usesAuth(pred),
      ReadPredicate.render(pred)
    )

  def public[S, AuthContext, A]: ReadRule[S, AuthContext, A] =
    new ReadRule(AccessRule.public, Nil, dependsOnAuthContext = false, rendered = "public")

  def hidden[S, AuthContext, A]: ReadRule[S, AuthContext, A] =
    new ReadRule(AccessRule.deny(), Nil, dependsOnAuthContext = false, rendered = "hidden")

  // Both verdicts are fixed for a given actor (logged-in? / actor.id == row.userOf?) and never read
  // the precomputed AuthContext, so they don't need re-evaluation when only the AuthContext changes.
  def authenticated[S, AuthContext, A]: ReadRule[S, AuthContext, A] =
    new ReadRule(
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
    entity.decoder.decodeJson(Json.fromFields(row)).toOption.exists(rule.allows(_, ctx))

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
    defs.get(entity) match
      case Some(ed) if ed.system => false
      case None => allowUnlisted
      case Some(_) =>
        byName.get(entity) match
          case Some(e) => e.allowsJson(row, ctx)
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
    val schemaDb = db.as[S]
    buildAuthContext(actorUser(actor, schemaDb))(using schemaDb)

  final def buildAuthContextForAdmitted(admitted: Option[User], db: TypedDb[Any]): AuthContext =
    buildAuthContext(admitted)(using db.as[S])

  final def visibleState(
      actor: Option[RefTo[User]],
      db: TypedDb[Any],
      defs: Map[EntityName, EntityDef[?]]
  ): (AuthContext, VisibleState) =
    val authContext = buildAuthContextFor(actor, db)
    (authContext, visibleStateWithAuthContext(actor, db.as[S], defs, authContext))

  final def visibleDb(
      actor: Option[RefTo[User]],
      db: TypedDb[Any],
      defs: Map[EntityName, EntityDef[?]]
  ): RawDb =
    visibleState(actor, db, defs)._2.toRawDb

  /** Filters supplied row payloads using admission, context, and dependencies from currentDb. */
  private[marcel] final def filterReadableRows(
      actor: Option[RefTo[User]],
      currentDb: TypedDb[Any],
      rows: DbRows,
      defs: Map[EntityName, EntityDef[?]]
  ): DbRows =
    val access = accessAt(actor, currentDb)
    rows.flatMap { case (entity, candidates) =>
      val readable = candidates.filter((_, row) => rules.visible(entity, row, access, defs))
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
    keys.filter(visibleRow(_, access, defs).isDefined)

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
    def isAllowed(version: E): Boolean = rules.isVisibleAs(entityDef, version, access)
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
    rules.entry(entity).exists(_.rule.dependencies.exists(_.entities.exists(touched)))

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
    val candidates = candidateRows(touched, authChanged = false, current, current, defs)
    val currentDb = state.db.as[S]
    val admitted = actorUser(actor, currentDb)
    val ctx = AccessCtx(admitted, currentDb, buildAuthContext(admitted)(using currentDb))
    def isUnbounded(entity: EntityName): Boolean = defs.get(entity).exists(_.unbounded)

    var upserts: DbRows = Map.empty
    var deletes = Map.empty[EntityName, Set[Ref]]
    candidates.foreach { key =>
      current.get(key.entity).flatMap(_.get(key.ref)) match
        case Some(row) if rules.visible(key.entity, row, ctx, defs) =>
          if !isUnbounded(key.entity) then upserts = addUpsert(upserts, key.entity, key.ref, row)
        case _ =>
          deletes = addDelete(deletes, key.entity, key.ref)
    }
    DbPatch(baseCursor, state.cursor, upserts, deletes, clientReqIdsFrom(tail))

  final def patchForCommit(
      actor: Option[RefTo[User]],
      previousAuthContext: AuthContext,
      previous: VisibleState,
      commit: Commit,
      defs: Map[EntityName, EntityDef[?]]
  ): (DbPatch, AuthContext, VisibleState) =
    val (patch, nextAuthContext) =
      patchFrom(
        actor,
        previousAuthContext,
        previous.rows.get,
        previous.rows.keySet,
        commit,
        defs
      )
    val nextRows =
      patch.upserts
        .foldLeft(previous.rows -- patch.deletes.toList.flatMap { case (entity, refs) =>
          refs.map(RowKey(entity, _))
        }) { case (acc, (entity, rows)) =>
          rows.foldLeft(acc) { case (a, (ref, row)) => a.updated(RowKey(entity, ref), row) }
        }
    (patch, nextAuthContext, VisibleState(nextRows))

  /** What `commit` changes in the rows `actor` sees, equal to the patch of [[patchForCommit]] from
    * the actor's whole [[visibleState]] before it. Read rules run only on rows the commit can
    * change.
    */
  private[marcel] final def patchOfCommit(
      actor: Option[RefTo[User]],
      commit: Commit,
      defs: Map[EntityName, EntityDef[?]]
  ): DbPatch =
    val access = accessAt(actor, commit.beforeDb)
    val (patch, _) =
      patchFrom(
        actor,
        access.authContext,
        visibleRow(_, access, defs),
        rowKeys(commit.before),
        commit,
        defs
      )
    patch

  /** The row at `key` in the db `access` reads, when its read rule allows it there. */
  private def visibleRow(
      key: RowKey,
      access: AccessCtx[S, AuthContext],
      defs: Map[EntityName, EntityDef[?]]
  ): Option[EntityInstance] =
    access.db.rawDb
      .get(key.entity)
      .flatMap(_.get(key.ref))
      .filter(rules.visible(key.entity, _, access, defs))

  private def patchFrom(
      actor: Option[RefTo[User]],
      previousAuthContext: AuthContext,
      previouslyVisible: RowKey => Option[EntityInstance],
      previousKeys: => Set[RowKey],
      commit: Commit,
      defs: Map[EntityName, EntityDef[?]]
  ): (DbPatch, AuthContext) =
    val afterDb = commit.afterDb.as[S]
    val hydratedActor = actorUser(actor, afterDb)
    val nextAuthContext = buildAuthContext(hydratedActor)(using afterDb)
    val hasActorChanged =
      actorUser(actor, commit.beforeDb.as[S]) != hydratedActor
    val hasContextChanged = nextAuthContext != previousAuthContext
    val candidates =
      if hasActorChanged then
        (previousKeys ++ rowKeys(commit.after))
          .filter(key => defs.get(key.entity).forall(!_.system))
      else
        candidateRows(
          touchedRefs(commit.events),
          hasContextChanged,
          commit.before,
          commit.after,
          defs
        )
    val access = AccessCtx(hydratedActor, afterDb, nextAuthContext)

    var upserts: DbRows = Map.empty
    var deletes = Map.empty[EntityName, Set[Ref]]

    candidates.foreach { key =>
      val before = previouslyVisible(key)
      visibleRow(key, access, defs) match
        case Some(row) =>
          if !before.contains(row) then upserts = addUpsert(upserts, key.entity, key.ref, row)
        case None =>
          if before.isDefined then deletes = addDelete(deletes, key.entity, key.ref)
    }

    val patch =
      DbPatch(commit.baseCursor, commit.cursor, upserts, deletes, clientReqIdsFrom(commit.events))
    (patch, nextAuthContext)

  private def rowKeys(db: RawDb): Set[RowKey] =
    db.toSet.flatMap { case (entity, rows) => rows.keySet.map(RowKey(entity, _)) }

  private def visibleStateWithAuthContext(
      actor: Option[RefTo[User]],
      db: TypedDb[S],
      defs: Map[EntityName, EntityDef[?]],
      authContext: AuthContext
  ): VisibleState =
    val ctx = AccessCtx(actorUser(actor, db), db, authContext)
    val rows = db.rawDb.toList.flatMap { case (entity, entityRows) =>
      entityRows.toList.collect {
        case (ref, row) if rules.visible(entity, row, ctx, defs) =>
          RowKey(entity, ref) -> row
      }
    }.toMap
    VisibleState(rows)

  private def candidateRows(
      touched: Map[EntityName, Set[Ref]],
      authChanged: Boolean,
      before: RawDb,
      after: RawDb,
      defs: Map[EntityName, EntityDef[?]]
  ): Set[RowKey] =
    val direct = touched.toList.flatMap { case (entity, refs) =>
      refs.map(RowKey(entity, _))
    }.toSet

    val authCandidates =
      if !authChanged then Set.empty[RowKey]
      else
        rules.entries
          .filter(_.rule.dependsOnAuthContext)
          .flatMap { entry =>
            val entity = entry.entityName
            val refs = before
              .getOrElse(entity, Map.empty)
              .keySet ++ after.getOrElse(entity, Map.empty).keySet
            refs.map(RowKey(entity, _))
          }
          .toSet

    val dependencyCandidates =
      rules.entries.flatMap(_.affectedByDependencies(touched, before, after)).toSet

    (direct ++ authCandidates ++ dependencyCandidates).filter { key =>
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

  private def accessAt(actor: Option[RefTo[User]], db: TypedDb[Any]): AccessCtx[S, AuthContext] =
    val typedDb = db.as[S]
    val admitted = actorUser(actor, typedDb)
    AccessCtx(admitted, typedDb, buildAuthContext(admitted)(using typedDb))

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
