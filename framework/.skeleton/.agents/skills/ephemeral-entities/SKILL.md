---
name: "ephemeral-entities"
description: "Use when state should be live but NOT saved — presence / who's online, live cursors (Figma-style), 'is typing' indicators, throwaway/unsaved chat, high-frequency game state (player positions), live telemetry where only the latest value matters. Covers the `@ephemeral` annotation: same primitive as a normal entity (identical commands/handlers/queries/views), but its events never touch the durable log — the in-memory projection holds the current rows, lost on restart. Includes the durable→ephemeral ref ban, presence-by-user pattern, the reaper cron for stale rows, and the @ephemeral @unbounded memory note."
---

# ephemeral-entities — live-only state via `@ephemeral`

Mark an entity `@ephemeral` when its data is real-time but disposable: it
should sync to every client live, but does NOT belong in the durable,
auditable log. Cursors/presence, "is typing", an unsaved huddle chat, 30fps
game positions. An `@ephemeral` entity is, for you, **identical to a normal
entity** — same `case class`, `New<E>`, commands, `Handler`/`PureHandler`,
`.create`/`.update`/`.delete`, queries, nav-graph, ReadPolicy and Tyrian view.
The ONLY difference is one annotation.

<!-- compile-check -->
```scala
@ephemeral
@ownedBy("userId")        // runtime stamps userId from the actor; not on NewPresence
@uniqueKeys("userId")     // one presence row per user
case class Presence(
    id: RefTo[Presence],
    createdAt: Instant,
    updatedAt: Instant,
    userId: RefTo[User],  // ephemeral -> durable ref is FINE
    status: PresenceStatus,
    lastSeenAt: Instant,
    cursorX: Option[Int],
    cursorY: Option[Int]
) extends Entity[Presence] derives MarcelCodec, MarcelEntity:
  def user(using db: Db): Option[User] = userId.resolve

object Presence extends MarcelEntityCompanion[Presence]

case class NewPresence(
    status: PresenceStatus,
    lastSeenAt: Instant,
    cursorX: Option[Int],
    cursorY: Option[Int]
) derives MarcelCodec

enum PresenceStatus derives EnumCodec:
  case Online, Away
```

The heartbeat uses an ordinary handler. It is an exception to the rule that a
create-or-update command writes the whole value: its update leaves `status`
alone, because writing `Online` would undo an `Away`. Its query lives in the
aggregate's Repository, as every query does (`db-aggregates` skill):

<!-- compile-check -->
```scala
// shared/repositories/PresenceRepository.scala
/** Root aggregate: Presence, one row per connected user. */
object PresenceRepository:
  def ofUser(userId: RefTo[User])(using db: Db): Option[Presence] =
    db.presences.where(_.userId == userId).headOption

  def lastSeenBefore(cutoff: Instant)(using db: Db): List[Presence] =
    db.presences.where(_.lastSeenAt.isBefore(cutoff))

// jvm/Handlers.scala
object HeartbeatHandler extends Handler(HeartbeatCommand):
  def handle(args: HeartbeatCommand, actor: User, ports: CommandPorts)(using db: Db) =
    val now = ports.clock.now_!()
    val draft = PresenceRepository.ofUser(actor.id) match
      case Some(presence) =>
        presence.update(_.copy(lastSeenAt = now, cursorX = args.x, cursorY = args.y)).draft
      case None =>
        val presence = NewPresence(PresenceStatus.Online, now, cursorX = args.x, cursorY = args.y)
        Presence.create(presence).draft
    Right(List(draft))
```

## What "ephemeral" actually means

- Events touching an ephemeral entity **never reach the durable log** — the
  in-memory projection holds the current rows. So `db.presences.all` reads them
  exactly like any entity **while the process lives** — it is NOT empty.
- A command whose ONLY effect is ephemeral writes **nothing** to the log (not
  even its bookkeeping), so a 30Hz heartbeat does not bloat anything.
- State is **lost on every restart/reload/redeploy** (no log to replay). That
  is the contract — only use `@ephemeral` for data you are happy to lose. A
  fresh client gets the current rows in the initial snapshot (so a joiner sees
  existing cursors immediately); a reconnecting client re-hydrates from the next
  live updates.
- Everything else is unchanged: ReadPolicy still filters per viewer (presence is
  exactly where you want row-level visibility), the Tyrian view re-renders in
  real time, optimistic updates work.

## The one rule: a durable entity may NOT reference an ephemeral one

A durable row survives restart; an ephemeral target does not, so a
`RefTo[Ephemeral]` on a durable entity would dangle. This is a **compile error**
that names the field — you cannot get it wrong. The reverse is always fine:
`Presence.userId: RefTo[User]` (ephemeral → durable) is exactly right. If you
need the link, put the `RefTo` on the ephemeral side.

## Cleaning up stale rows (reaper)

Ephemeral rows are removed by an ordinary `delete` — on an explicit "left"
command, or by an `AppCron` that sweeps stale rows (`scheduling` skill;
crons run at most once a minute). There is no special machinery: the delete
events broadcast like any other, so connected clients drop the row (no
ghost cursors).

The cron emits an `AppEvent`, and a `DomainEventHandler` deletes the stale
rows. Both run as the system, so each declares its write scope: the cron's
covers the event and the rows its handler deletes, the handler's covers the
rows. Register the cron in `AppMain.crons` and the handler in
`AppMain.eventHandlers`.

<!-- compile-check -->
```scala
import marcel.effects.IdempotentWriteEffect
import marcel.events.EventCtx
import marcel.jobs.{AppCron, JobError}
import scala.concurrent.duration.DurationInt

case class ReapPresenceRequested() extends AppEvent derives MarcelCodec
given AppEventMeta[ReapPresenceRequested] = AppEvent.derived[ReapPresenceRequested]

val reapPresenceCron: AppCron =
  AppCron.every(
    1.minute,
    key = "reap-presence",
    systemWriteScope = AsyncWriteScope(
      entities = Set(MarcelEntity.of[Presence].name),
      appEvents = Set(summon[AppEventMeta[ReapPresenceRequested]].eventType)
    )
  )(ReapPresenceRequested().produced)

object ReapPresenceHandler extends DomainEventHandler[ReapPresenceRequested]("reap-presence"):
  override def systemWriteScope: AsyncWriteScope =
    AsyncWriteScope.ofEntities(MarcelEntity.of[Presence].name)

  def handle(event: ReapPresenceRequested, ctx: EventCtx, ports: Ports)(using
      db: Db,
      cap: IdempotentWriteEffect
  ): Either[JobError, List[EventDraft]] =
    val cutoff = ports.clock.now_!().minusSeconds(60)
    Right(PresenceRepository.lastSeenBefore(cutoff).map(_.delete))
```

## `@ephemeral @unbounded` (throwaway chat) — mind memory

For a high-volume ephemeral collection (an unsaved chat log), pair `@ephemeral`
with `@unbounded` so the client reads slices (`db.huddleMessages.latest(50)`).
There is no log to spill to, so the server projection holds every row until
deleted — bound it with a reaper cron (trim to the last N, or by age). Bounded ephemeral
collections (presence keyed by user, one row per match) are self-bounded and
need no reaper beyond stale-row cleanup.

## When NOT to use it

If the data must survive a restart, have a history, or appear in time-travel /
as-of views, it is durable — do not mark it `@ephemeral`. Order history, chat
you intend to keep, anything the admin would expect to still be there tomorrow:
leave it a normal entity.
