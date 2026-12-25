# Command port calls without an idempotency key in framework 90.0.0

A command handler holds only `ReadEffect`, which carries no idempotency key.
A command may run more than once, and every run makes its `CommandPorts` `_!`
calls live, so a port that forwarded the key has none to send and a provider no
longer deduplicates its repeats. A `ReadEffect` method that writes still
compiles.

Find each `CommandPorts` `_!` body that read `EffectCall.idempotencyKey` (it no
longer compiles), and each `CommandPorts` method declared `ReadEffect` that
charges, sends a message or creates a provider record. Move each one out of
the command:

- Declare the method `NonIdempotentWriteEffect` and have the command emit a tracked
  effect that calls it (`tracked-effect` skill). When the provider honors an
  idempotency key, choose `ProviderIdempotent` delivery and forward the
  capability's key: `(using write: NonIdempotentWriteEffect)`, then
  `write.idempotencyKey`. Otherwise choose `AtMostOnce`. Mark the emission
  `.awaited(timeout)` when the response must wait for the result.
- When the call mirrors app state into another system, run it from a
  `LatestJobHandler` with `ConvergentWriteEffect` instead (`scheduling` skill).

Reads and computations such as an LLM call stay in the command unchanged.

The upgrade is done when no command handler reaches a call that charges, sends
or creates something, and the app compiles. Report each port you changed and
how.
