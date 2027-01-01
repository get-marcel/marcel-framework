---
name: "invariants"
description: "Use when a business rule constrains MULTIPLE rows together — capacity limits ('max 10 guests per table', 'at most 1 active sprint per project', 'per-assignee WIP limit'), stock/quota sums ('never oversell'), no-double-booking on time ranges, cross-row consistency ('task due date after project start', 'child's two refs must agree'). Covers Invariant.count/sum/noOverlap/row/sameParent, Invariants.exhaustive in shared/Invariants.scala, dynamic bounds reading the parent row, .dependsOn re-check triggers, and why these rules must NOT live in handler/validate code."
---

# invariants — Declared cross-entity business rules

Stateful rules that span multiple rows are declared ONCE in
`shared/Invariants.scala`, never hand-rolled in handlers or
`CommandSpec.validate`. The writer evaluates them on the post-batch
projection inside the single-writer lock, so they:

- hold on EVERY write path: commands, generic updates, migrations,
  cascades, delayed/cron emissions — a rule you declare cannot be
  forgotten in the next handler that touches the same rows;
- are race-free by construction: two simultaneous "book the last
  seat" commands cannot both pass (the check runs serialized, after
  the batch is folded);
- run identically in the browser before dispatch (the declaration is
  pure shared code) — "capacity full" renders without a round trip;
- are re-validated against replayed data at boot; violations fail
  boot loudly (fix with a migration).

A violation rejects the whole batch with `OperationError.Conflict`
(code `INVARIANT_VIOLATION`, or the entry's own `.code(...)`), persisted as `CommandRejected` — same
path as uniqueness. Never re-check the same rule in the handler and
never catch the rejection.

## Declaring

`Invariants.exhaustive[Schema]` requires every app entity to appear
at least once — `Invariant.none[E]` is the explicit opt-out. Add the
entity's entry in the same edit that adds it to `Schema` (the build
breaks otherwise). Multiple invariants per entity are fine; `none`
must be alone.

The violation message is a definition from `shared/Copy.scala` — `.message` and
`Invariant.row` take no English literal, because that sentence is user-facing
and gets translated. Declare them first:

<!-- compile-check-skip: copy(...) compiles only inside app.Copy -->
```scala
// shared/Copy.scala
val tableIsFull = copy("This table seats {capacity} and would have {guests} confirmed guests.")
val sprintAlreadyActive = copy("This project already has an active sprint.")
val notEnoughStock = copy("Only {stock} in stock, and {needed} would be needed.")
val roomAlreadyBooked = copy("This room is already booked for that time.")
val partyDoesNotFitRoom = copy("The party does not fit in this room.")
```

Each kind of entry, as it appears in the list:

<!-- compile-check -->
```scala
import marcel.i18n.Message

val confirmedGuestsFitTheTable =
  Invariant.count[Guest](_.tableId)
    .where(_.rsvp == Rsvp.Confirmed)
    .atMost((table, db) => table.capacity)
    .message(violation =>
      Message(
        Copy.tableIsFull,
        "capacity" -> violation.limit,
        "guests" -> violation.measured
      )
    )

val oneActiveSprintPerProject =
  Invariant.count[Sprint](_.projectId)
    .where(_.status == SprintStatus.Active)
    .atMost(1)
    .message(Copy.sprintAlreadyActive)

val allocationsWithinStock =
  Invariant.sum[Allocation](groupBy = _.itemId, of = _.qty)
    .atMost((item, db) => item.stock)
    .message(violation =>
      Message(
        Copy.notEnoughStock,
        "stock" -> violation.limit,
        "needed" -> violation.measured
      )
    )

val noDoubleBookedRoom =
  Invariant.noOverlap[RoomBooking](_.roomId)
    .range(_.period)
    .message(Copy.roomAlreadyBooked)

val partyFitsTheRoom =
  Invariant.row[RoomBooking](Copy.partyDoesNotFitRoom)((booking, db) =>
    db.view[Room].find(booking.roomId).forall(room => booking.partySize <= room.seats)
  ).dependsOn(_.roomId)

val guestSitsAtOwnWedding =
  Invariant.sameParent[Guest, Table, Wedding](_.tableId, via = _.weddingId, mustEqual = _.weddingId)
```

- **`count`** counts rows per parent. The bound may be a constant or vary per
  parent: it receives the hydrated parent row and can read more through
  `db.view[...]`. Rows whose optional ref is `None` (unseated guests) don't
  count; `.where` is an optional row predicate, which makes "one active X per
  Y" a one-liner.
- **`sum`** bounds a summed field per parent: stock, budgets, quotas.
- **`.code(RuleErrors.TableFull)`** on any entry replaces `INVARIANT_VIOLATION`. Add it
  when the contract declares the rule's code, or when a command marks the fields to fix
  (`whenRejectedShows`, `db-aggregates` skill).
- **The message of a `count` or `sum`** is a definition without placeholders, or
  a function that fills them from the violation: `group` is the parent row (the
  key itself for a value key), `limit` the bound, and `measured` the count or sum
  with the refused change already in it. Whoever is refused reads the sentence,
  so take from `group` only what they may see.
- **`noOverlap`** is an exclusion constraint over half-open `[start, end)`
  intervals per key. `.range` takes the row's `DateTimeInterval` or
  `DateInterval` value: `.range(_.period)`, or `.range(b => b.hours.on(b.date))`
  for a day plus `TimeOfDayInterval` hours. Touching spans do not conflict,
  and two date intervals conflict when they share a day. A
  `stay: DateInterval.Exclusive` does not hold its check-out day, so the next
  guest can check in that day. The key can be a ref or a value (a room code,
  a date string). A `period` derived from a start plus a captured
  `PositiveDuration` is `DateTimeInterval.starting(startAt, serviceDuration)`,
  which needs no invariant to stay valid.
- **`row`** checks one row against others. Read them through `db.view[Room]`,
  not `db.rooms`: the declaration is schema-erased. Declare every foreign row
  the check reads with `.dependsOn` / `.dependsOnOptional`, so edits there
  re-check it.
- **`sameParent`** keeps a diamond coherent: the guest's table must belong to
  the guest's own wedding.

`shared/Invariants.scala` lists them, with `Invariant.none` for every entity
that has no rule:

<!-- compile-check-skip: Invariants.exhaustive[Schema] must name every entity of the app's own Schema -->
```scala
val AppInvariants: InvariantSet =
  Invariants.exhaustive[Schema](
    confirmedGuestsFitTheTable,
    guestSitsAtOwnWedding,
    oneActiveSprintPerProject,
    allocationsWithinStock,
    noDoubleBookedRoom,
    partyFitsTheRoom,
    Invariant.none[Wedding],
    Invariant.none[Table],
    Invariant.none[Project],
    Invariant.none[StockItem],
    Invariant.none[Room]
  )
```

Wire-up (the skeleton already has both):
- `jvm/AppMain.scala`: `override val invariants: InvariantSet = AppInvariants`
- `js/App.scala`: `val invariants: InvariantSet = AppInvariants`

## Limits that depend on the current time

"At most 3 unexpired vouchers per person" cannot be a `count` with
`Instant.now()` in `.where`. Pick one:

- **The row has a status that says it ended.** A temporal rule sets the
  status at the deadline (`temporal-rules` skill), and the invariant
  counts `.where(_.status == VoucherStatus.Active)`. The slot frees
  when that job runs, moments after the deadline.
- **The limit must follow the exact instant, or no status exists.**
  Declare a `WriteConstraint` in `jvm/` and compare with `ctx.instant`,
  the transaction's own time. It runs on the server only, for each new
  write that `verbs` names, a migration's included. Boot never runs it
  on the rows already saved.

Its sentence is a definition too:

<!-- compile-check-skip: copy(...) compiles only inside app.Copy -->
```scala
// shared/Copy.scala
val tooManyVouchers = copy(
  "Too many unexpired vouchers. The limit is {limit} per person, and this would make {count}."
)
```

The constraint fills it with the limit and the count:

<!-- compile-check -->
```scala
import marcel.i18n.Message

case class Voucher(
    id: RefTo[Voucher],
    createdAt: Instant,
    updatedAt: Instant,
    holderId: RefTo[User],
    expiresAt: Instant
) extends Entity[Voucher] derives MarcelCodec, MarcelEntity:
  def holder(using db: Db): Option[User] = holderId.resolve

object VoucherWriteConstraints:
  private val maxUnexpiredVouchers = 3

  val all: WriteConstraintSet = WriteConstraintSet(
    WriteConstraint.on[Voucher](
      ruleId = "three-unexpired-vouchers-per-person",
      code = RuleErrors.TooManyVouchers,
      verbs = Set(MutationVerb.Create, MutationVerb.Update)
    ) { ctx =>
      val countsOverLimit = ctx
        .touchedAfter[Voucher]()
        .map { voucher =>
          ctx.after
            .view[Voucher]
            .count(row =>
              (row.holderId == voucher.holderId) && row.expiresAt.isAfter(ctx.instant)
            )
        }
        .filter(_ > maxUnexpiredVouchers)
      WriteConstraint.rejectFirst(countsOverLimit)(count =>
        Message(Copy.tooManyVouchers, "limit" -> maxUnexpiredVouchers, "count" -> count)
      )
    }
  )
```

Register it from `AppMain.writeConstraints` (`db-aggregates` skill). Two
bookings of one resource at the same time need no clock: use
`noOverlap`.

## Semantics worth knowing

- **Post-batch evaluation.** The check runs on the state AFTER the
  whole batch is applied. Moving a guest between tables, or
  delete-one-create-one in the same command, nets out — no
  "exclude the row being moved" ceremony.
- **A row's group, amount and range come from the row alone.** The
  runtime keeps what the group key, `of`, `.where` and `.range` return
  beside the saved row and calls them again only when the row changes.
  None of them may read the clock or anything else outside the row. For
  a limit on what is still open now, see "Limits that depend on the
  current time".
- **`Option` group keys**: rows where the key is `None` don't
  participate (same convention as `@uniqueKeys` nulls).
- **Ref-keyed groups re-check automatically when the parent changes.**
  `count[Guest](_.tableId).atMost((table, _) => table.capacity)`:
  lowering `capacity` below the current count is rejected on the spot.
  Deleting the parent dissolves the group (no check).
- **Bounds reading OTHER state need a declared trigger.** If `atMost`
  reads something not on the hydrated parent (e.g. a `Settings`
  singleton), chain `.dependsOnAll[Settings]` — otherwise edits to
  `Settings` won't re-check until the next direct write (the boot
  backstop still catches it).
- **`atLeast` applies to groups that exist.** Deleting the last child
  of a parent violates `atLeast(1)`; deleting the parent in the same
  batch is fine.

## What is NOT an invariant

- Input format/range checks on a single field → domain primitives
  (`NonEmptyString`, `BoundedInt`, …) and `MarcelValidator`.
- Per-command argument checks (this command's args make no sense) →
  `CommandSpec.validate`.
- Who may do it → `access` rules.
- Status-transition legality → the entity's workflow
  (`workflow-state-machine` skill).
- "Cannot delete X while it has Ys" → `@onDelete(Restrict)`.
- One field unique across rows → `@uniqueKeys`.
- A mutation-time rule that existing rows need not satisfy at boot
  → a write constraint (`db-aggregates` skill).

## Tests

Drive the rule through the runtime in `RuntimeSpec` style: invoke the
command that fills the group, then assert the N+1th invocation is
rejected with `INVARIANT_VIOLATION`, or with the entry's own code (and that a `CommandRejected`
event is persisted). For pure checks, `Invariants.validate(set, defs,
TypedDb.detached(state), events)` is directly callable with hand-built
events.
