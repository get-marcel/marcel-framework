---
name: "workflow-state-machine"
description: "Use when an entity has a status/lifecycle enum with rules about which moves are allowed — approval flows (draft→submitted→approved), order lifecycle (placed→paid→shipped), tickets, publishing. Covers the `Transitions` declaration on the entity companion, explicit transition handlers via `Handler(Entity.transition.command)`, per-transition access/guards, terminal states, async reactions via `OnTransition` (e.g. send email on approve), and what the writer enforces."
---

# workflow-state-machine — Declarative lifecycle via `Transitions`

When an entity's status field has rules ("can only approve a submitted
ticket", "shipped orders can't go back to placed"), do NOT hand-roll
checks in `validate`/handlers. Declare the state machine once on the
entity companion, as a `given` — that single `given Transitions[E,
Status]` IS the entity's lifecycle: it is what the runtime summons
(`EntityWorkflow[E]`) and the only set of edges the writer enforces.
The framework enforces it on EVERY write path and gives every
transition a reusable command spec and UI affordances from the same
declaration. Declaring the state machine publishes NO endpoints: each
transition is moved only by a handler you write and register.

<!-- compile-check -->
```scala
// shared/Entities.scala
import AppAccess.AppScope

enum ExpenseStatus derives EnumCodec:
  case Draft, Submitted, Approved, Rejected

case class Expense(
    id: RefTo[Expense],
    createdAt: Instant,
    updatedAt: Instant,
    title: String,
    amountCents: MoneyCents["USD"],
    approverId: Option[RefTo[User]],
    status: ExpenseStatus
) extends Entity[Expense] derives MarcelCodec, MarcelEntity:
  def approver(using db: Db): Option[User] = approverId.flatMap(_.resolve)

object Expense extends MarcelEntityCompanion[Expense]:
  // Vals let other code name an edge (Expense.approve).
  val submit = transition[Expense, ExpenseStatus](
    "submit",
    from = ExpenseStatus.Draft,
    to = ExpenseStatus.Submitted
  )
  val approve = transition[Expense, ExpenseStatus](
    "approve",
    from = ExpenseStatus.Submitted,
    to = ExpenseStatus.Approved,
    access = AccessRule.requireScope(AppScope.Approver),
    guard = (expense, ctx) => ctx.actor.exists(a => expense.approverId.contains(a.id))
  )
  val reject = transition[Expense, ExpenseStatus](
    "reject",
    from = ExpenseStatus.Submitted,
    to = ExpenseStatus.Rejected,
    access = AccessRule.requireScope(AppScope.Approver)
  )

  // ONE per entity, and it must be a `given` — this exact declaration is what
  // the runtime registers. A second Transitions[...] held in a plain val (a
  // shape mirroring the contract, a leftover from an edit) enforces nothing: a
  // handler drafting ITS transitions compiles and then dies on the write with
  // INVALID_TRANSITION_LABEL. app scaffold reads this one only and reports
  // every other declaration (UNREGISTERED_LIFECYCLE_DECLARATION, or
  // AMBIGUOUS_LIFECYCLE_DECLARATION when two `given`s compete). A new
  // transition goes HERE, never beside it.
  given workflow: Transitions[Expense, ExpenseStatus] =
    Transitions[Expense, ExpenseStatus](_.status)(
      initial = ExpenseStatus.Draft,
      submit,
      approve,
      reject
    )(terminal = Set(ExpenseStatus.Approved, ExpenseStatus.Rejected))
```

## What the one declaration buys you

1. **A ready-made command spec per transition — but NO auto-published
   endpoint.** `Expense.approve.command` is a complete spec named
   `<Entity><Transition>Command` (`ExpenseApproveCommand`, …) with args
   `{"id": <ref>}`: friendly pre-flight errors (`NOT_FOUND`,
   `ILLEGAL_TRANSITION`), the transition's `access`/`guard` enforced,
   and the transition name recorded on the persisted `FieldUpdated`
   ("who approved, when" is the record's history: each entry's
   `transitions`, `origin` and `at`). To expose it, write
   and register the handler explicitly:

   <!-- compile-check -->
   ```scala
   // jvm/Handlers.scala — the plain case is one line of body:
   object ExpenseSubmitHandler extends PureHandler(Expense.submit.command)
   ```

   A use case whose command already owns the edge (its own spec,
   validation, and access) emits the move with
   `Expense.approve.draft(expense.id)` instead — do NOT also register a
   transition handler for that edge (one door per edge).
   `marcel app scaffold` scaffolds an explicit spec and handler for eligible
   orphan transitions (no owning use case); orphan edges with custom or
   anon-reachable access fail contract validation instead.
2. **Writer enforcement on every write path.** Even a generic update
   command that patches `status`, a migration, or a delayed emission is
   rejected if the move is not a declared edge (`ILLEGAL_TRANSITION`).
   Rows in a `terminal` state are frozen (any update rejected,
   `TERMINAL_STATE`). Creates must start at `initial`
   (`INVALID_INITIAL_STATE`). You never re-check transition legality in
   a handler.
3. **UI affordances.** `Expense.workflow.enabled(row, actor, db)`
   returns exactly the transitions this actor may perform on this row
   now — render one button per entry; dispatch the command that owns
   the edge.

## Construction rules (fail loudly at boot/test)

- Every enum case must play a role (initial, terminal, or on an edge) —
  a forgotten case is a compile-adjacent error, not silent.
- Terminal states cannot have outgoing edges; transition names must be
  unique (the name, not the `from -> to` pair, identifies an edge).
- Optional: `deletableFrom = Some(Set(...))` restricts which states
  allow deleting the row (default: any).
- `access` defaults to `AccessRule.authenticated`; `guard` receives the
  decoded row + `AccessCtx` (actor) for row-level rules like "only the
  assignee".
- `access` must NOT be anonymously reachable — `AccessRule.public` and
  custom rules are rejected at construction. A transition command authorizes
  by id alone, so an anonymous rule would let anyone holding a leaked or
  guessed id move the row. Existing-entity transitions require authenticated,
  scoped, or owner access; a guest flow must establish a real account identity.

## Two transitions on the same move (parallel edges)

When the same `from -> to` move means different things — because of WHO
performs it, or of the CIRCUMSTANCE it happens in (the payment expired,
a webhook reported the charge back, support waived the window) — declare
it once per meaning with different names instead of folding them into
one transition:

<!-- compile-check -->
```scala
import AppAccess.AppScope
import RentalStatus.{Cancelled, Confirmed}

enum RentalStatus derives EnumCodec:
  case Confirmed, Cancelled

case class Rental(
    id: RefTo[Rental],
    createdAt: Instant,
    updatedAt: Instant,
    customerId: RefTo[User],
    status: RentalStatus
) extends Entity[Rental] derives MarcelCodec, MarcelEntity:
  def customer(using db: Db): Option[User] = customerId.resolve

object Rental extends MarcelEntityCompanion[Rental]:
  val customerCancel = transition[Rental, RentalStatus](
    "customer-cancel", from = Confirmed, to = Cancelled,
    guard = (rental, ctx) => ctx.actor.exists(_.id == rental.customerId))
  val adminCancel = transition[Rental, RentalStatus](
    "admin-cancel", from = Confirmed, to = Cancelled,
    access = AccessRule.requireScope(AppScope.ManageMembers))
  val expireCancel = transition[Rental, RentalStatus](
    "expire-cancel", from = Confirmed, to = Cancelled) // emitted by a temporal rule

  given workflow: Transitions[Rental, RentalStatus] =
    Transitions[Rental, RentalStatus](_.status)(
      initial = Confirmed,
      customerCancel,
      adminCancel,
      expireCancel
    )(terminal = Set(Cancelled))
```

Each edge keeps its own access, guard, derived command
(`RentalCustomerCancelCommand` / `RentalAdminCancelCommand`) and audit
label, and `enabled` returns only the ones this actor may perform. The
label is what tells them apart everywhere downstream, so a patch moving
`Confirmed -> Cancelled` MUST name the edge it performs — emit it with
`Rental.adminCancel.draft(id)` rather than hand-patching the field, or
the writer rejects the write (`INVALID_TRANSITION_LABEL`).

## Reacting to a transition (collateral effects)

Decision rule: **should the effect's failure block the transition?**

**No (almost always — email, webhook delivery):** declare an
`OnTransition` reaction. For a `NonIdempotentWriteEffect` call, the reaction returns a
tracked effect intent: it runs at-least-once and only decides that the
collateral effect is needed; its captured/materialized effect handler owns
delivery and retries. A write that may repeat (a CRM upsert, with
`IdempotentWriteEffect`) runs in the reaction itself and maps its `Left` to
`JobError.Retryable`, as
`external-effect` shows. Register the reaction in `MarcelApp`'s
`eventHandlers` and any effect handler in `effectHandlers`. `OnTransition` is
schema-agnostic, so its db is `TypedDb[Any]`; for typed reads in the body, retype it once
with `given typed: Db = db.as[Schema]`.

<!-- compile-check -->
```scala
// jvm/Handlers.scala
import marcel.events.{EventCtx, OnTransition}
import marcel.jobs.JobError
import scala.language.implicitConversions

object ExpenseApprovedEmail extends OnTransition[Expense, Ports](Expense.approve):
  def onTransition(expense: Expense, ctx: EventCtx, ports: Ports)(using
      db: TypedDb[Any],
      cap: IdempotentWriteEffect
  ): Either[JobError, List[EventDraft]] =
    Right(List(ExpenseApprovedEmailRequested(expense.id)))
```

**Yes (charge a card before `Approved`):** give the transition handler a custom body with
an awaited tracked effect while keeping the spec's access/guard validation (extend
`Handler(Expense.approve.command)`). The effect handler performs the charge and, only on
success, reloads the row and re-runs the transition's access/guard with the principal
captured in `EffectCtx` before returning the raw transition draft. Handle terminal
failure and unknown local completion explicitly. Never call the charge port inline.

<!-- compile-check -->
```scala
// jvm/Handlers.scala
import scala.concurrent.duration.*

object ExpenseApproveHandler extends Handler(Expense.approve.command):
  def handle(args: TransitionArgs[Expense], proof: Unit, ports: CommandPorts)(using db: Db) =
    for
      expense <- db.expenses.findOrReject(args.id, "EXPENSE_NOT_FOUND")
    yield List(ChargeExpenseRequested(expense.id, expense.amountCents).awaited(15.seconds))

class ChargeExpenseHandler
    extends CapturedAsyncHandler[ChargeExpenseRequested, PaymentError, ChargeId]:
  private def approvalStillAllowed(expense: Expense, ctx: EffectCtx)(using db: Db): Boolean =
    val actor = ctx.principal match
      case JobPrincipal.Actor(Some(actorId)) => db.view[User].find(actorId)
      case _ => None
    Expense.workflow
      .enabled(expense, actor, db)
      .exists(_.name == Expense.approve.name)

  def execute(req: ChargeExpenseRequested, ctx: EffectCtx, ports: Ports)(using
      cap: NonIdempotentWriteEffect
  ) =
    ports.payments.charge_!(req.amountCents)

  def onSucceeded(req: ChargeExpenseRequested, ctx: EffectCtx, charge: ChargeId)(using
      db: Db
  ) =
    db.expenses.find(req.expenseId) match
      case Some(current) if approvalStillAllowed(current, ctx) =>
        List(Expense.approve.draft(req.expenseId))
      case _ =>
        List(
          ExpenseChargeNeedsReview(
            req.expenseId,
            s"charge ${charge.value} succeeded, but the approve transition is no longer allowed"
          ).produced
        )

  def onSkipped(req: ChargeExpenseRequested, ctx: EffectCtx, reason: String)(using db: Db) = Nil

  def onTerminalFailure(
      req: ChargeExpenseRequested,
      ctx: EffectCtx,
      failure: TerminalFailure[PaymentError]
  )(using db: Db) =
    failure match
      case TerminalFailure.Known(error) =>
        List(ExpenseChargeRefused(req.expenseId, error).produced)
      case TerminalFailure.RetriesExhausted(_) | TerminalFailure.Unrunnable(_) |
          TerminalFailure.ConfirmedByOperator(_) =>
        List(ExpenseChargeFailed(req.expenseId, failure.toString).produced)

  def onNeedsManualReconciliation(
      req: ChargeExpenseRequested,
      ctx: EffectCtx,
      required: ReconciliationRequired
  )(using db: Db) =
    List(ExpenseChargeNeedsReview(req.expenseId, required.reason).produced)
```

A refusal is not a success: the payment port returns a declined card as
`Left(PortFailure.Known(PaymentError.CardDeclined))` (`external-effect`, "Known
errors"), so `Right` carries only the charge and `onSucceeded` never sees a refusal.
The worker ends the effect without a retry and hands the error to
`onTerminalFailure`, typed. Define the three outcome events as app domain events and
register a handler for each: an event with no handler is refused
(`APP_EVENT_UNHANDLED`). The `ExpenseChargeRefused` handler reads its `PaymentError` and
sets the state the requester sees and their next action: another card for
`CardDeclined`, a price change for `AmountTooSmall` (`tracked-effect`, "The last hop").
`approvalStillAllowed` rehydrates the current
actor, and `Transitions.enabled` rebuilds the workflow's schema-agnostic `AccessCtx` with
the current DB and `Unit` auth context, exactly as the workflow API does for actor/row rules. It does not reconstruct an app-specific
`AuthContext`; rules that depend on app-specific precomputed facts belong in a custom
command and need a framework-owned reauthorization path before raw async completion.

## What this skill does NOT cover

- Cross-row rules (capacity, no-overlap) — declare them as invariants
  (`invariants` skill) or as write constraints (`db-aggregates` skill).
- Deleting rows that other rows point at — `@onDelete` policy.
- Status-like fields with NO movement rules (any value to any value):
  just use a plain enum field, no `Transitions`.

## Abandonment and recovery

Before finalizing a lifecycle specification,
record for every nonterminal state whether remaining there indefinitely is
valid and what happens if the expected next action never occurs. Account for
the responsible user leaving or changing their mind, and the effect on anyone
else waiting. Define the applicable cancellation, recovery, reassignment, or
expiration behavior.

Choose behavior appropriate to the app: a saved draft may remain indefinitely
and be resumed later; an approval request may allow withdrawal or reassignment;
a temporary reservation may expire and release capacity. These are possible
policies, not requirements for every lifecycle.
