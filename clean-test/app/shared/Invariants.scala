package app

import marcel.rules.*

// Declared cross-entity invariants — the stateful business rules of the app.
//
// The writer enforces these on EVERY write path (commands, generic updates, migrations,
// cascades, delayed/cron emissions) inside the single-writer lock, on the post-batch
// projection — so they are race-free by construction ("no overbooking the last seat" holds
// even for two simultaneous commands). The browser evaluates the SAME declarations before
// dispatch, so "capacity full" renders without a round trip. At boot, replayed data is
// re-validated against newly declared invariants and violations fail loudly.
//
// Every app entity must appear at least once. `Invariant.none[E]` is the explicit
// "no invariants" declaration — choose it consciously, in the same edit that adds the
// entity to Schema. Multiple invariants per entity are fine.
//
// Violation messages come from shared/Copy.scala; invariant declarations never embed English.
// What does NOT belong here: input format checks (domain primitives / MarcelValidator),
// per-command argument checks (`CommandSpec.validate`), authorization (`access` rules),
// status-transition legality (the entity's `Transitions` workflow).
val AppInvariants: InvariantSet =
  Invariants.exhaustive[Schema](
    // Add each new entity's invariants or an explicit Invariant.none[E] in the same edit.
    Invariant.none[ShoppingItem]
  )
