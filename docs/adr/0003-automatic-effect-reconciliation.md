---
status: accepted
---

# Unknown effect outcomes are looked up by a separate reconciliation job

A tracked effect whose provider outcome stays unknown enters `AutoReconciling`
when its handler declares `Reconciliation.Automatic`: an at-most-once attempt
that got no answer or crashed mid-call, or a provider-idempotent effect whose
retries ended after an unanswered attempt. A
dedicated **reconciliation job** then asks the provider what became of the
call, a bounded number of times, and only a finding settles the effect. When
the lookups run out, cannot run, or the handler is no longer automatic, the
effect parks in `NeedsManualReconciliation` as before.

Recorded for FEL-579.

## Why

Most unknown outcomes are a timeout on a call the provider completed. Parking
every one of them for a person turned a routine network blip into operator
work, and a person could only answer by reading the provider's dashboard,
which a lookup can do for them.

The lookups run in their own job instead of as retries of the execution job.
The execution job's attempts are provider calls; mixing lookups into them
would make "attempt" mean two things and would let a retry policy re-send an
at-most-once call. A separate job is a second carrier of the same effect,
linked as `ExecutionLink.Reconciling`, and inherits the carrier rules: one
live carrier per effect, and every end of the job settles or parks the effect
in the same write. Boot repairs an `AutoReconciling` effect that lost its job.

A lookup never re-sends. Finding nothing means "look again", and the policy's
end means "ask a person". Re-sending on no finding would turn a slow provider
into a double charge.

Two new facts record the phase, instead of reusing the operator's resolution
event: `EffectAutoReconciliationStarted` and `EffectReconciled`. Reusing the
operator event would need an invented user and a prose explanation, and would
lose the known error of a found failure.

## Consequences

- Hooks can run long after the call: up to about an hour of lookups, or days
  later when a person confirms success. The command that requests the effect
  stores a token on the row and in the request; hooks act only while the two
  match, so a late answer cannot settle a sibling effect's row.
- A person's "succeeded" on an automatic handler, for a park whose cause
  names one call, returns the effect to `AutoReconciling` for one lookup
  instead of settling at once, so the hook receives the provider's real
  result when the provider has it. When the lookup finds a failure, the
  provider's answer wins: the effect ends `Failed` and `onTerminalFailure`
  runs.
- A late provider success that arrives during `AutoReconciling` settles the
  effect `Sent` and cancels the reconciliation job in the same write.
- `.awaited` answers stay pending across the phase; the effect row shows
  `AutoReconciling`.
