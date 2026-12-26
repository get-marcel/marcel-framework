---
name: "partial-entities"
description: "Read before marking any entity `@unbounded` or assuming a growing collection needs it. Use it when one viewer's post-auth visible set is unbounded, as with a busy chat channel, one account's years-long activity trail, or a public catalog. Owner/tenant-scoped collections that stay human-scale per viewer, like one user's tasks or one project's members, are instant even when the global table grows. Covers client slice reads with `referencing`, `referencingByField`, `latest`, and `find` returning Slice/SliceOne with a Pending state, full server reads with `.asFull.find`, WS slice subscriptions triggered automatically by view reads, and the rules for validate/optimisticHint/invariants. Default to instant when unsure. Switching from instant to unbounded later is a compiler-guided flip."
---

# partial-entities — `@unbounded` for unbounded collections

By default every entity is **instant**: the whole visible collection
ships to the browser and lives in its memory. That is correct for most
entities (tables, settings, projects, members — bounded, small). It is
wrong for collections that grow forever. Mark those `@unbounded`:

<!-- compile-check -->
```scala
@unbounded
case class ChannelPost(
    id: RefTo[ChannelPost],
    createdAt: Instant,
    updatedAt: Instant,
    channelId: RefTo[Channel],
    body: NonEmptyString
) extends Entity[ChannelPost] derives MarcelCodec, MarcelEntity:
  def channel(using db: Db): Option[Channel] = channelId.resolve

object ChannelPost extends MarcelEntityCompanion[ChannelPost]
```

**Don't decide on "does it grow forever?"** — almost everything does
(users, orders, even tasks accumulate). Growth of the *global* table is
the wrong test, because the client never holds the global table: it
holds what the read policy lets *this viewer* see. Decide on these two,
and reach for `@unbounded` only when **both** are true:

1. **Is one viewer's visible set itself unbounded?** Not the whole
   table — what a single actor sees after the read policy filters it. If
   visibility is owner/tenant-scoped (`sameUser`, owner ref) and one
   scope's set stays human-scale — one person's tasks, one project's
   members — the client cache is already bounded. Stay **instant**, even
   though rows pile up globally. `@unbounded` is for when a *single
   slice key's* stream is the firehose: every message in one busy
   channel, one account's multi-year activity trail, a public catalog
   nobody's `where` can shrink.
2. **Is the access slice-shaped, not scan-shaped?** `@unbounded` deletes
   `.all`/`.where`/`.count` from the client and exposes `referencing`,
   `latest`, and `find`. If the entity's main screen is "show/filter/count *all* of
   them" (a todo list, a settings table), you'd be deleting the exact
   methods that screen is built on and rebuilding it out of `latest(n)`
   windows + Pending folds — more code, skeleton flicker, counting
   pushed into handlers, for nothing. That screen wants instant.

**When unsure, default instant — the upgrade is cheap and safe.** Going
instant → `@unbounded` later is a pure code change (no log rewrite, no
codec break, zero data risk), and it's compiler-guided: the moment you
add the annotation, every client `.all`/`.where`/`.count` stops
compiling and walks you to each call site to convert. So you never have
to "future-proof" by paying the slice tax up front — ship instant, and
flip only if a real firehose appears. Premature `@unbounded` is a pure
loss: you pay the tax on day one for a payoff that may never arrive.

A todo app's `task` entity is the canonical *wrong* pick: owner-scoped
(one user's set is small) and scan-shaped (the whole UI is filter/count
over all tasks). It's instant.

## What changes in pages (client)

The client never holds the full collection, so `db.channelPosts` exposes
slice accessors. `referencing` reads the rows pointing at a parent.
`latest(n)` reads the newest n rows, newest first. `find` reads a single row.

<!-- compile-check -->
```scala
def channelSlices(channelRef: RefTo[Channel], window: Int, postRef: RefTo[ChannelPost])(using
    db: Db
): (Slice[ChannelPost], Slice[ChannelPost], SliceOne[ChannelPost]) =
  (
    db.channelPosts.referencing(_.channelId, channelRef),
    db.channelPosts.latest(window),
    db.channelPosts.find(postRef)
  )
```

A `Slice` is `Pending` (hydration in flight — render a skeleton) or
`Ready(rows)` (complete for that key, kept live by the server). Handle
both with one `fold`; never branch manually:

<!-- compile-check-skip: page code; the Scala.js snippet fixture's Schema holds no entity -->
```scala
db.channelPosts.referencing(_.channelId, m.channel).fold(SliceView.skeleton(3)) { posts =>
  div(_class := "flex flex-col gap-2")(posts.map(renderPost)*)
}
```

`SliceView(slice)(render)` is the same fold with that default skeleton.

Hydration is automatic: rendering a `Pending` slice makes the shell
subscribe over the WebSocket; when rows arrive the page re-renders and
the same read answers `Ready`. The page declares nothing and fetches
nothing.

**"Load more" is just a wider window.** Keep the window size in the
page model and read `db.channelPosts.latest(m.window)` in `view`; the next
render's wider read hydrates the gap:

<!-- compile-check-skip: one case of a page's update match -->
```scala
case Msg.LoadOlder => (m.copy(window = m.window + 50), PageEffect.None)
```

## Reading the full collection on the JVM

The JVM holds the full projection. Use `.asFull.find` for an immediate
`Option` and `.asFull.referencing` for a `List`. The handler can also
call `findOrReject` directly on the entity.

<!-- compile-check -->
```scala
def serverReads(channelRef: RefTo[Channel], postRef: RefTo[ChannelPost])(using
    db: Db
): (Option[ChannelPost], List[ChannelPost]) =
  val posts = db.channelPosts.asFull
  (posts.find(postRef), posts.referencing(_.channelId, channelRef))
```

## Rules and gotchas

- **`validate` / `optimisticHint` cannot scan a partial entity.** They
  are shared code (compiled for the browser too), so `.all`/`.where`
  there fails the JS compile. Cross-row checks against a partial
  entity belong in the handler (or in a declared invariant — see
  below). `optimisticHint` can still CREATE/UPDATE rows of a partial
  entity — that's unaffected.
- **Invariants over a partial entity still work** (the writer enforces
  them server-side, race-free), but the client skips them in the
  optimistic pre-flight — a violation surfaces on the POST round-trip
  instead of instantly. Don't duplicate the check in page code.
- **Slice keys come from required `RefTo` fields.**
  `referencing(_.channelId, channelRef)` uses the typed selector.
  Use `referencingByField("channelId", ref)` with a field name and a raw `Ref`.
- `referencing` orders rows by `createdAt` ascending, like `.all`.
- **Don't declare entity URL routes on a partial entity's rows** (the
  route guard resolves entity args against local data eagerly). Use a
  plain ref arg in the route and `find(ref)` in the page.
- Every slice is covered in JVM tests. The framework's Scala.js tests
  exercise the `Pending` state.
- **Reconnects sometimes re-download the full snapshot — expected, not
  a bug.** The incremental catch-up falls back to a full snapshot
  whenever the viewer's auth facts may have changed while offline, and
  the check is entity-granular: since `buildAuthContext` reads the
  `user` entity (actor hydration), ANY user-row write during the
  offline window (a registration, someone's password change) triggers
  the fallback for logged-in viewers. Don't "debug" this; row-level
  refinement is planned framework work.
