---
name: "live-query"
description: "Use when a page shows a value computed from app data its reader does not fully hold — a count, total, top-N, ranking or availability over rows the read policy hides or a partial entity leaves out. In the AppContract it is a `live-query` use case."
---

# live-query — server-computed reads of app data that stay current

A **live query** is a value the server computes from the whole database for one
reader and one set of arguments. The page watches it; the server runs it again
after a commit changes an entity it read, and the new value reaches the page
over the same sync connection that carries entity rows. It has no HTTP route and
appends no events.

## Which read is it

Decide by where the inputs live:

| The read needs | Write | AppContract |
|---|---|---|
| Only rows the reader already holds | A pure function in `shared/repositories/<Root>Repository.scala`, read by the page over its `db` (`db-aggregates` skill) | No use case; the navigation's `shows` |
| App data the reader does not fully hold: rows the read policy hides, or the unsynced part of a partial entity | A live query (this skill) | `live-query` |
| An external service, a secret or a port | A `ServerQuery` (`server-query` skill) | `external-query` |

A read that needs both app data and a port is an `external-query`. A read that
feeds a write happens inside the command handler, which records what it saw.

## The pieces

### 1. Spec — `shared/Queries.scala`

<!-- compile-check -->
```scala
case class ConfirmedAppointmentCountQuery(from: Instant, until: Instant) derives MarcelCodec

object ConfirmedAppointmentCountQuery
    extends AuthedLiveQuery[ConfirmedAppointmentCountQuery, Int]:
  def access = AccessRule.authenticated[Schema, ConfirmedAppointmentCountQuery]
```

`AuthedLiveQuery[A, R]` proves `User`; `PublicLiveQuery[A, R]` proves `Unit`, the
same proof vocabulary as `Authed` / `Public`. Both aliases live in
`shared/Entities.scala`. An app whose `Entities.scala` lacks them adds
`type AuthedLiveQuery[A, R] = LiveQuerySpec[Schema, AuthContext, A, User, R]` and
its `Unit` twin there, or extends `LiveQuerySpec[...]` directly, as
`marcel app scaffold` writes it.
A result that is a case class takes `derives MarcelCodec`. The result is the full
value: return what the page renders, such as a count or the rows of a ranking,
and keep it small.

### 2. Query and handler

<!-- compile-check -->
```scala
// shared/repositories/AppointmentRepository.scala
/** Root aggregate: Appointment. */
object AppointmentRepository:
  def confirmedCount(from: Instant, until: Instant)(using db: Db): Int =
    db.appointments.count(appointment =>
      appointment.status == AppointmentStatus.Confirmed &&
        !appointment.startAt.isBefore(from) && appointment.startAt.isBefore(until)
    )

// jvm/
object ConfirmedAppointmentCountHandler
    extends LiveQueryHandler(ConfirmedAppointmentCountQuery):
  def run(args: ConfirmedAppointmentCountQuery, actor: User)(using db: Db): Int =
    AppointmentRepository.confirmedCount(args.from, args.until)
```

`run` receives the proof its `access` rule returned and the server's full `db`.
A public spec's handler extends `PublicLiveQueryHandler(Spec)`, whose `run(args)`
takes no actor.

`run` reads only `db`, `args` and the proof (`actor` here), because the server
runs it again whenever the data changes and each run must give the same answer
for the same data:

- It takes no ports and no clock. Every date or instant the result depends on
  is an argument the page supplies, as `from` and `until` are here: pass today's
  date instead of calling `AppTime.today()`. The Repository functions `run`
  calls follow the same rule. `marcel app verify` reports a clock read, a port
  call or other IO written in `run` itself as `DIRECT_IO_IN_HANDLER`.
- It returns the value itself. A domain refusal belongs in the `access` rule;
  a throw reaches the page as a failed run.
- The computation is a function of the root's Repository, so a command and the
  live query agree on the rule.

### 3. Register it — `jvm/AppMain.scala`

<!-- compile-check-skip: an override, which compiles only inside the AppMain object -->
```scala
override def liveQueries: List[LiveQueryHandler[?, AuthContext, ?, ?, ?]] =
  List(ConfirmedAppointmentCountHandler)
```

### 4. Page — read it in `view`

`Spec.watch(args)` returns a `Live[R]`: `Pending` until the first result
arrives, then `Ready(value)`. Call it while `view` runs, with arguments derived
from the model: in `view`, or in an app method or local def `view` calls (a
reusable helper takes the spec object as an argument). A read in `init`,
`update`, an event handler or a lambda stored for later keeps nothing current;
`marcel app verify` catches all but the stored lambda. It needs no model field,
no `Msg` and no `update` case.

<!-- compile-check-js -->
```scala
// js/pages/AgendaPage.scala
import java.time.Instant
import scala.annotation.unused

object AgendaPage:

  case class Model(from: Instant, until: Instant)

  enum Msg:
    case NoOp

  def view(
      model: Model,
      @unused db: Db,
      @unused user: User,
      @unused authContext: AuthContext
  ): Html[Msg] =
    ConfirmedAppointmentCountQuery
      .watch(ConfirmedAppointmentCountQuery(model.from, model.until))
      .fold(SliceView.skeleton(1))(count => p(text(s"$count confirmed")))
```

- The value stays current while every `view` call reads it. A `view` call that
  skips the read stops the updates, and the next read starts from `Pending`.
- New arguments are a new read: it is `Pending` until its first result. Render
  the pending case, as `fold` requires.
- A denied run, or a result this client cannot decode, reads `Pending`. A
  failed run keeps its last result, or reads `Pending` when it has none. Each
  case shows one framework notice, once while the page keeps reading the same
  arguments. The page handles no error.

## Contract

Declare a `live-query` use case with its `args`, `result` and `access`, and name
its id in the `uses` of every navigation that shows it (`app-contract` skill).
`marcel app scaffold` writes the spec, a handler stub and a TODO in each page it
creates; `marcel app verify` reports `QUERY_NOT_CONSUMED` until that page's
`view` calls `watch`.

## Test

Use `.watch` to assert the result and `.watchExpecting` to assert an access
refusal in a scenario. The `tests` skill shows both steps and how to assert an
exact `Spec.access` rule code.
