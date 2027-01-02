---
name: "db-aggregates"
description: "Use when adding or changing a DDD root aggregate, a non-trivial Db query, or domain write behavior. Defines shared/repositories/<Root>Repository.scala for pure visible-state reads, jvm/services/<Root>Service.scala for authoritative domain decisions/drafts/effect orchestration, and thin handlers as adapters."
---

# Root aggregates — Repository + Service + thin handlers

Every DDD root aggregate has two possible homes:

```text
shared/repositories/<Root>Repository.scala
jvm/services/<Root>Service.scala
```

Both folders already exist in the workspace, each holding only a README. Create the per-root
files there; never park domain logic in an unaffiliated `*Logic.scala`.

`<Root>Repository` is the shared read side. It is a Scala `object`; methods take `(using db: Db)`
and query only the caller's visible projection. The same methods can run in handlers and Tyrian.

`<Root>Service` is the authoritative JVM write side. It is a Scala `object`; methods take
`(using db: Db)`, make domain decisions, compose repositories, and return typed errors or drafts.
Commands, jobs, event handlers and migrations reuse it whenever they perform the same operation.

Handlers are adapters: receive typed input and proven access, pass domain context to the service,
and return/translate its result. Do not trap a business rule in one handler.

## Aggregate boundary

Group entities by lifecycle and invariants:

1. A child that cannot exist without root `A` belongs to `A`.
2. Entities that must change together to preserve a rule normally share a root.
3. Independent lifecycles are separate roots connected by `RefTo`.
4. A one-entity root still gets a repository; add a service only when writes become non-trivial.

Each repository/service header names the root, owned entities, why they belong together, and the
cross-aggregate boundary.

## Repository template

<!-- compile-check -->
```scala
package app

import marcel.core.*

/** Root aggregate: Checklist.
  * Entities owned: Checklist, ChecklistItem.
  * Why: items have no lifecycle outside a checklist.
  * Boundary: User is independent and referenced through RefTo[User].
  *
  * Read side only: a Repository never creates drafts, calls effects, authorizes, or decides a
  * mutation. Despite the conventional name, Marcel repositories never have save/update/delete.
  */
object ChecklistRepository:
  def items(checklistId: RefTo[Checklist])(using db: Db): List[ChecklistItem] =
    db.checklistItems.referencing(_.checklistId, checklistId)

  def openItems(checklistId: RefTo[Checklist])(using db: Db): List[ChecklistItem] =
    items(checklistId).filterNot(_.isDone)
```

Repository rules:

- Use `shared/repositories`, `object <Root>Repository`, and `(using db: Db)`.
- Named queries, joins, sorts and derived read values belong here. When the requested value is a
  board, balance, score, stock level, or other fold of discrete facts, read
  [`create-entity`](../create-entity/SKILL.md#model-discrete-changes-as-immutable-facts), then
  implement the named fold here.
- A derived read value gets a named case class in `shared/`, reused by every consumer of the
  derivation. When the contract declares the shape, `marcel app scaffold` already scaffolded that case
  class under the name its position derives — `<Query>Result`, `<Query>Item`, `<Parent><Field>` —
  and tests written against the scaffold spell exactly that name. **Keep it.** `marcel app scaffold`
  compares the type by structure, so a rename passes the contract check and silently breaks every
  test that was written first; rename only together with those tests, and only when the noun really
  earns it.
- Never import another aggregate's Repository. Cross-aggregate composition for a write belongs in
  the Service that owns the write; page-only composition stays in the page.
- The browser sees a ReadPolicy-filtered/possibly partial `Db`. `@unbounded` full scans are JVM-only.
  A derived value over rows the page holds stays here; the `live-query` skill's table places
  every other read.
- A bare `db.X.find(id)` may remain inline when it carries no domain meaning.

## Service template

<!-- compile-check -->
```scala
package app

import marcel.core.*
import marcel.entity.*
import marcel.effects.{Clock, ReadEffect}

/** Authoritative write behavior for the Checklist root aggregate. */
object ChecklistService:
  /** Checking off the last open item completes its checklist; a checked item writes nothing. */
  def checkOff(itemId: RefTo[ChecklistItem], clock: Clock)(using
      db: Db,
      cap: ReadEffect
  ): Either[OperationError, List[EventDraft]] =
    db.checklistItems.findOrReject(itemId, "CHECKLIST_ITEM_NOT_FOUND").map { item =>
      if item.isDone then Nil
      else
        val stillOpen = ChecklistRepository.openItems(item.checklistId).filterNot(_.id == itemId)
        val completionDrafts =
          if stillOpen.nonEmpty then Nil
          else
            item.checklist.toList.map(_.update(_.copy(completedAt = Some(clock.now_!()))).draft)
        item.update(_.copy(isDone = true)).draft :: completionDrafts
    }
```

Service rules:

- Put entity-existence decisions, mutation policies, cross-entity consistency, lifecycle behavior
  not represented by `Transitions`, draft creation, and effect/job/event intents here.
- Accept individual effect ports and the narrow capability required by the operation. Never accept
  the whole `CommandPorts`/`Ports` registry.
- Non-idempotent external work remains an `EffectRequested` committed before execution.
- A root needs a Service when a write has a blocking domain rule, is non-trivial, or can originate
  from more than one command/job/event/migration. Framework-derived one-line CRUD may stay direct.

## Thin handler

<!-- compile-check -->
```scala
object CheckOffItemHandler extends Handler(CheckOffItemCommand):
  def handle(args: CheckOffItemCommand, actor: User, ports: CommandPorts)(using db: Db) =
    ChecklistService.checkOff(args.itemId, ports.clock)
```

The handler may adapt input/proof/error shape. It must not independently reimplement the service's
queries, business decisions, or entity drafts.

## Validation versus authoritative enforcement

`CommandSpec.validate` stays shared for fast form/optimistic feedback. If the same blocking mutation
rule must hold for every origin, also declare a JVM `WriteConstraint` and register its literal set
from `AppMain.writeConstraints`. This duplication is intentional:

- validation improves UX but a migration/job can bypass it;
- the write constraint is evaluated by the writer for every new append;
- constraints never run during historical replay or boot-state validation;
- use an `Invariant` instead only for a timeless property that every existing row must satisfy.

<!-- compile-check -->
```scala
import marcel.i18n.Message

object ChecklistWriteConstraints:
  val all: WriteConstraintSet = WriteConstraintSet(
    WriteConstraint.on[ChecklistItem](
      ruleId = "no-items-on-completed-checklist",
      code = RuleErrors.ChecklistCompleted,
      verbs = Set(MutationVerb.Create)
    ) { ctx =>
      val isAddingToCompleted = ctx.touchedAfter[ChecklistItem]().exists { item =>
        ctx.after.view[Checklist].find(item.checklistId).exists(_.completedAt.isDefined)
      }
      WriteConstraint.rejectWhen(isAddingToCompleted)(Message(Copy.checklistAlreadyCompleted))
    }
  )
```

Register it in `AppMain.scala` with
`override val writeConstraints: WriteConstraintSet = ChecklistWriteConstraints.all`.
Keep the named `all` value, set literal, and metadata constant so `marcel app verify`
can verify registration. Conditional registries are rejected. The `code` comes from
`RuleErrors` and the sentence is a `Copy` definition, passed through `reject`,
`rejectFirst`, `rejectWhen` or `rejectUnless`.

## Show a refusal where the person fixes it

A rule that the writer checks knows no form field, so its message shows at the
foot of the form. When the person fixes it in certain fields, say which in the
command that they sent:

<!-- compile-check -->
```scala
case class SaveExpenseCommand(amount: Int, overrideReason: Option[String]) derives MarcelCodec

object SaveExpenseCommand extends Authed[SaveExpenseCommand]:
  def access = AccessRule.authenticated[Schema, SaveExpenseCommand]
  def validate(args: SaveExpenseCommand, db: Db, clock: Clock) = Nil
  def optimisticHint(args: SaveExpenseCommand, db: Db) = Nil
  override def whenRejectedShows(
      args: SaveExpenseCommand,
      rejection: Rejection[SaveExpenseCommand]
  ) = rejection.code match
    case RuleErrors.BudgetBlocked => rejection.at(_.amount, _.overrideReason)
    case FrameworkErrors.UniquenessViolation => rejection.withMessage(Copy.expenseRepeated)
    case _ => rejection
```

- `at` marks each field and shows the message once, under the first of them that
  the page shows. With none on the page, the message stays at the foot of the form.
  The page needs no code beyond `FormUi.fieldErrors` for each field.
- Mark a field of a `Patch` by its path:
  `rejection.at(FormPath.within[EditExpenseCommand](_.expense)(_.title))`. A second
  `.at` adds fields.
- It runs in the browser, for the optimistic check and the server's answer alike. The
  command stays refused, and the log keeps the original error. A button shows only
  the message.
- An edit conflict does not reach it: `whenDataChangedSinceSeen` decides that one.
- An invariant refuses with `INVARIANT_VIOLATION` unless it has its own `.code(...)`
  (`invariants` skill).

## Frontend use

Tyrian's `view(model, db)` receives `db` positionally. Lift it once and reuse the same
repository:

<!-- compile-check -->
```scala
def checklistProgress(checklistId: RefTo[Checklist], db: Db): String =
  given Db = db
  val open = ChecklistRepository.openItems(checklistId).size
  s"$open open"
```

Never place Services or WriteConstraint declarations in `shared/`; that would expose authoritative
write behavior to Scala.js.
