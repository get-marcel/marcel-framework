package marcel.core

import marcel.macros.EffectMacro

/** Marker typeclass for app-level effect ports.
  *
  * An "effect port" wraps an external interaction (HTTP, SDK, file IO, time, randomness) with a
  * narrow trait the handler depends on. The concrete `object FooLive extends Foo derives Effect`
  * provides the real implementation; tests substitute a fake by extending `FooLive` and overriding
  * the IO method(s).
  *
  * Deriving `Effect` runs a compile-time check on the surrounding class/object, enforcing the
  * conventions the framework relies on for testability and replay determinism. See `EffectMacro`
  * for the full rule list and error messages. Brief summary:
  *
  *   1. Methods ending in `_!` (the IO marker) must be NON-final — fakes need to override them. 2.
  *      Methods NOT ending in `_!` must be `final` — they are pure helpers, not substitutable. 3.
  *      No method returns an async wrapper (`Future`, `IO`, `Task`, `CompletableFuture`,
  *      `fs2.Stream`, ...). Marcel handlers run synchronously on threads that may block. If a
  *      library returns `Future`, await it inline with a finite timeout in the `_!` body. 4. At
  *      least one `_!` method is overridable (public or `protected`). Private `_!` helpers are
  *      allowed for internal decomposition; the public surface is what fakes substitute. 5. No
  *      `var` at the effect level — replay-friendly state lives in the event log, not in effect
  *      instances. 6. Pure (final) methods must not transitively call any `_!` method. The IO
  *      suffix propagates upward: if you call IO, your name carries `_!`. Enforced by the
  *      TYPECHECKER through capability propagation (see rule 8), not by body inspection. 7. The
  *      `_!` suffix is well-formed: a single `_!` exactly at the end, no `__!` / `_!_` / mid-name
  *      occurrences. 8. Every `_!` method — public or private — declares exactly one effect
  *      capability, and non-`_!` methods declare none.
  *
  * The macro runs at the `derives Effect` site — i.e., on the concrete `object FooLive extends Foo
  * derives Effect`, not on the trait. Live is where method bodies actually live (pure `final`
  * helpers + `_!` orchestrators); the trait carries only the contract for fakes.
  *
  * See the `external-effect` skill for the full convention and a worked example.
  */
trait Effect[T]

object Effect:
  inline def derived[T]: Effect[T] = ${ EffectMacro.deriveImpl[T] }
