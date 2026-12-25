package app

import io.circe.Json
import marcel.codec.*
import marcel.core.*
import marcel.effects.Clock
import marcel.entity.*
import marcel.policy.*
import marcel.values.*

import java.time.{Instant, LocalDate, LocalTime, YearMonth}

// Specs are cross-compiled so validation and optimistic behavior are identical on client and server.
//
// Convention: the args case class and its companion object live together;
// the companion IS the spec. `name` defaults to the spec's class/object
// name (no manual declaration when you follow the
// `object XCommand extends Authed[XCommand]` shape). The args
// codecs come from `derives MarcelCodec` on the args case class — the framework
// wrapper that makes `Instant` fields round-trip as epoch millis (see
// `Entities.scala` for the full story; `Codec.AsObject` is a known footgun here).
//
// Naming: command args + spec are `<Verb><Subject>Command` (the `Command`
// suffix is mandatory — it becomes part of the wire name since
// `CommandSpec.name` is derived from the class name). The matching handler
// is `<Verb><Subject>Handler` (drop `Command` before appending `Handler`,
// so the pair reads `XxxCommand` + `XxxHandler`, NOT `XxxCommandHandler`).
// The access rule's proof type is exactly what the handler receives; public commands therefore
// cannot accidentally use a `User` actor.
// Every app command must declare `access`. Use `AccessRule.public` only for
// truly public commands, `AccessRule.authenticated` for logged-in actions, and
// app-owned helpers from `shared/Access.scala` for domain checks such as
// same-organization, owner-or-admin, project membership, etc. The runtime runs
// authorization after args validation and before the handler.
//
// Typical authenticated command:
//
//   object CreateItemCommand extends Authed[CreateItemCommand]:
//     def access = AccessRule.authenticated[Schema, CreateItemCommand]
//
// Frontend pages receive `actor: Option[User]` and `authContext: AuthContext`
// and can call `CreateItemCommand.canRun(args, actor, db, authContext)` or
// `form.submit(actor, db, authContext)` to hide/disable/reject controls locally.
// That is UX only; the server still runs the same `access` rule before the handler.
//
// Keep `validate(args, db, clock)` for non-auth stateful checks: capacity still
// available, uniqueness not expressible as `@uniqueKeys`, overlaps against
// existing rows, workflow transition allowed from current state, etc.
// `validate` IS enforced server-side before the handler, and re-runs after a
// read-set conflict — a direct POST cannot bypass it, so never re-check the
// same rule in the handler body.
// Placeholder so the file compiles before any command exists. Drop once
// you add the first `case class XxxCommand` / `object XxxCommand`.
private object Commands
