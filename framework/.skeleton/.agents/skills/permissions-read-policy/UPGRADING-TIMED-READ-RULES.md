# Read rules that change with time in framework 0.0.1

An open page no longer loses a row whose read rule turned false on its own. A
rule that reads the clock still compiles. A fresh load still applies it, except
in `ReadPredicate.where`, which reads the clock once, when the rule is built.
Before, the next commit that touched the row also removed it from open pages.
Now no later commit does, not even the one that deletes the row: it stays on
the page until the client loads a full snapshot. The same happens when a
`ReadRule.unsafeOpaque` lambda reads a row its `invalidation` does not
declare.

Done when no read rule reads the clock, every `unsafeOpaque` rule declares the
rows it reads, and the app's tests pass.

1. **Find the rules.** In the `rules` of the app's `ReadPolicy`, and in every
   helper they call, look for `Instant.now`, `LocalDate.now`, `AppTime.today`,
   `Clock` or any other source of the current time, and for each
   `unsafeOpaque`. Time read in `buildAuthContext` needs no change: the next
   commit still applies it to open pages.
2. **Move the moment into the row.** Give the entity a field that says the
   state, such as `isExpired: Boolean`, with a value for existing rows
   (`data-migration` skill). Write it from a temporal rule anchored on the
   instant the read rule compared with the clock (`temporal-rules` skill), and
   choose `AlreadyPast.FireNow`, so that rows already past it are written when
   the app boots.
3. **Read the field in the rule,** such as
   `ReadPredicate.where(offer => !offer.isExpired)`.
4. **Declare what an `unsafeOpaque` rule reads.** Rewrite it with
   `ReadPredicate.viaRef` where that can say it. Otherwise add each row the
   lambda reads through `ctx.db` to `invalidation`.
5. **Test the moment.** In a scenario, advance the time past the instant and
   check with `world.viewedBy(actor)` that the row is gone.

Report each rule you changed and the field that replaced its clock.
