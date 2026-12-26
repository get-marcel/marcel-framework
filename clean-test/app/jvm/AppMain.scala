//> using target.platform jvm

package app

import marcel.boot.*
import marcel.policy.*
import marcel.rules.*

import java.nio.file.{Path, Paths}

/** Loaded reflectively as the app's runtime composition root.
  *
  * Two ports type params — `CommandPorts` (visible in `Handler[A]`) and `Ports` (visible in
  * captured/materialized effect handlers, a superset that includes async-only ports like
  * `EmailSender`). The split makes calling `ports.emailSender.send_!(...)` from a command handler a
  * compile error, nudging the agent to emit an `EffectRequested` event instead. See the
  * `tracked-effect` skill. Naming the tuple type as the last type param (e.g. `MarcelApp[Schema,
  * AuthContext, CommandPorts, Ports, (CreateItemHandler.type, ToggleDoneHandler.type)]`) is what
  * enables the compile-time lint. Adding a handler is a three-step refactor: declare the spec in
  * Commands.scala, declare the handler in Handlers.scala, append both names to the tuple type AND
  * value here.
  */
object AppMain
    extends MarcelApp[
      Schema,
      AuthContext,
      CommandPorts,
      Ports,
      (
          AddShoppingItemHandler.type,
          MarkShoppingItemHandler.type,
          RemoveShoppingItemHandler.type
      )
    ]:

  val name: String = "demo"

  val dbPath: Path = Paths.get("demo/data/app.db")

  /** The app's English source manifest (shared/Copy.scala). `marcel i18n` reads the very same value
    * out of the packaged artifact, and the server renders enum fallbacks from it.
    */
  override def copy: marcel.i18n.CopyCatalog = Copy.definitions

  /** Sync ports a command handler calls inline; tests fake them (tests skill). */
  override val commandPorts: CommandPorts = CommandPorts()

  /** Full ports registry. Superset of [[commandPorts]] that includes async-only ports
    * (`EmailSender`, etc.). Threaded into every captured/materialized effect handler. This is the
    * registry `test/AppPorts.scala` declares the scenario fakes for.
    */
  override val ports: Ports = Ports()

  // Keep the handler tuple value and MarcelApp's tuple type in sync; the type drives compile-time linting.
  val handlers = (AddShoppingItemHandler, MarkShoppingItemHandler, RemoveShoppingItemHandler)

  // Add every app entity to `shared/Access.scala` as soon as it is added to Schema.
  override val readPolicy: ReadPolicy.Aux[Schema, AuthContext] = AppReadPolicy

  // Exhaustive row-level write policy — who may create/update/delete each entity's rows,
  // enforced by the writer below all handler code. Declared next to the read policy in
  // shared/Access.scala; add every app entity there as soon as it is added to Schema.
  override val writePolicy: WriteRules[Schema, AuthContext] = AppWritePolicy

  // Exhaustive cross-entity invariants (shared/Invariants.scala) — the writer enforces them on
  // every write path. Add every app entity there (or Invariant.none[E]) as soon as it is added
  // to Schema.
  override val invariants: InvariantSet = AppInvariants

  // Mutation-time domain policies live under jvm/ and are enforced by the writer for EVERY new
  // append origin (commands, migrations, jobs, events, crons). Unlike invariants, they are never
  // re-evaluated against historical state during replay/boot. Keep the returned set literal and
  // its metadata constant so `marcel app verify` can verify registration:
  //
  //   override val writeConstraints: WriteConstraintSet = AppointmentWriteConstraints.all
  //
  // Shared CommandSpec.validate may intentionally repeat the rule for client fail-fast UX.

  // Register every consumed AppEvent; accepting an unhandled event draft fails closed.
  // override val eventHandlers: List[marcel.events.EventHandler[?, Ports, ?]] = Nil

  // App-level crons — declarative schedules that produce domain events. `dailyAt`/
  // `weeklyOn` are interpreted in `AppTime.zone` (São Paulo, -03:00), not UTC.
  // Include the entire downstream event/entity budget in each cron's AsyncWriteScope.
  // override val crons: List[marcel.jobs.AppCron] = Nil
