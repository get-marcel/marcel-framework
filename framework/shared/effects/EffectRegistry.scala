package marcel.effects

import marcel.macros.EffectMacro

/** Compile-time proof that a ports registry (the app's `CommandPorts` / `Ports` case class)
  * contains only well-formed effect ports.
  *
  * `derives Effect` on each port's Live class is opt-in — a port written without it skips every
  * rule, including rule 8's capability discipline. This evidence closes that hole structurally:
  * ports cannot hide, because a handler reaches the outside world only through `ports.<port>`, so
  * every usable port is a field of the registry. Deriving `EffectRegistry` walks those fields and
  * runs the signature-level port rules (1–4, 7, 8) against each field's DECLARED type — the port
  * trait — with zero per-port ceremony. A sloppy port fails compilation at the summon site with the
  * same teach-the-rule message `derives Effect` produces.
  *
  * Summoned by `MarcelApp` as a using parameter (like `EffectRewire`), resolved at the app's
  * `object AppMain extends MarcelApp[...]` declaration where the effect types are concrete — apps
  * opt in by existing. `Unit` is the only non-case registry accepted, for effect-less apps. Any
  * other non-case or generic applied registry fails compilation: it cannot be inspected and
  * reconstructed consistently with the runtime's registered-port wrappers, so silently accepting it
  * would erase the claimed boundary.
  *
  * The Live-side `derives Effect` remains recommended: it additionally checks implementation-only
  * rules (no `var`, pure helpers `final` in the impl) that a trait-typed field cannot reveal.
  */
trait EffectRegistry[Ports]

object EffectRegistry:
  inline given derived[Ports]: EffectRegistry[Ports] = ${ EffectMacro.registryImpl[Ports] }
