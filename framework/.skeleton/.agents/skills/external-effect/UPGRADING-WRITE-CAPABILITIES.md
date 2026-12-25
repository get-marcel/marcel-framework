# Write capabilities in framework 98.0.0

A command now only reads. A method declared `ReadEffect` that writes still
compiles.

1. **Re-declare each `_!` method** by what its body does at the provider:
   does it read or write? If it writes, may it repeat? Change the Live class,
   every implementation, every fake and each helper that passes it on.

   | Old declaration | New declaration |
   |---|---|
   | `IdempotentEffect`, or `ReadEffect` before 98.0.0 | `ReadEffect` (reads), `IdempotentWriteEffect` (writes, may repeat) or `NonIdempotentWriteEffect` (writes, must not repeat) |
   | `AtMostOnceEffect` | `NonIdempotentWriteEffect`, whatever the body does: a tracked effect settles from that call's outcome |
   | `ConvergentEffect` | `ConvergentWriteEffect` |

2. **Update handler overrides**, test subclasses included:

   | Method | Holds |
   |---|---|
   | `DomainEventHandler.handle`, `OnTransition.onTransition`, `CapturedJobHandler.execute`, `MaterializedJobHandler.execute` | `IdempotentWriteEffect` |
   | `LatestJobHandler.execute` | `ConvergentWriteEffect` |
   | `CapturedAsyncHandler.execute`, `MaterializedAsyncHandler.execute` | `NonIdempotentWriteEffect` |

3. **Move each write out of a command, webhook, data migration or server
   query**; the compiler now rejects each such call:
   - May repeat: emit a new `AppEvent` whose `DomainEventHandler`, registered
     in `eventHandlers`, makes the call (`app-events`).
   - Must not repeat, or the response needs its result: emit a tracked effect,
     registered in `effectHandlers`, that makes it (`tracked-effect`), marked
     `.awaited(timeout)` when the response needs it; on timeout the response
     says `pending`.
   - A webhook or migration emits the same way once its `asyncWriteScope`
     permits the new event or effect. A server query's write moves to a
     command.
   - Drafts built from the write's result move to the handler that makes it.
   - A scenario asserting on a moved write first runs `.fireDue()` (event
     handlers, jobs) or `.drainEffects()` (tracked effects).

   Where a write cannot move this way, make the closest change that works and
   say so. Leave `.studio/app-contract.json` unchanged: Studio fails an
   upgrade that changes it, and nothing compares a command's `effects` with
   what it emits.

The upgrade is done when the app compiles, its tests pass, and no command,
webhook, data migration or server query calls a method declared as a write.
Report each method you re-declared, and tell the user for each moved write:

- It now happens after the command returns, unless the response awaits it.
- The command no longer fails when the write fails.
- The command cannot read back what it wrote.
- Writes from several commands may land in a different order; a value where
  the last write must win belongs in a latest job (`scheduling` skill).
