---
name: "add-field"
description: "Use when adding/changing/removing a field on an existing entity (e.g. 'add field X to Y', 'Y also needs to store Z', 'rename email to contact'). Covers the entity case class update, New<E> and patch shape changes, schema evolution via the typed builder (`evolutionFor[E].addField/removeField/renameField/transformField`), command spec updates, frontend form draft + input + view updates, and verification. For migrations that need to CREATE entities or BACKFILL field values across rows (cross-entity reshapes), use the `data-migration` skill instead — but note both skills produce a `Migration` object, just with different facets filled in."
---

# add-field

**When to use**: Add (or rename / remove / transform) a field on a
thing that already exists. The user says "add a field X to Y", "Y also
needs to store Z", "every Y must have Z", "rename email to contact" —
this skill.

This is the EVOLVE-an-entity flow: declare a `Migration` with a typed
`schemaEvolution` for the entity. The skeleton's `shared/Entities.scala`
and `shared/Commands.scala` docstrings explain the entity / spec
shapes themselves — this skill focuses on the migration mechanics.

## Where it touches

```
shared/Entities.scala                case class + New<E> updated
shared/Commands.scala                spec args + validate updated for new field
shared/Errors.scala                  entry if the new field has its own rejection
jvm/Handlers.scala                   handler logic if it reads/writes the field
jvm/<XxxMigration>.scala             NEW: Migration object with schemaEvolutions
jvm/AppMain.scala                    register: override val migrations = List(...)
js/pages/<E>Page.scala               form draft + input + view rendering (if user-facing)
.studio/app-contract.json               updated description if the create action changed
```

## Discovery

```ask
{
  "intro": "Vamos detalhar o campo novo.",
  "questions": [
    { "id": "entity",   "question": "Em qual coisa o campo entra?", "kind": "text", "placeholder": "ex: funcionário" },
    { "id": "field",    "question": "Nome do campo?", "kind": "text", "placeholder": "ex: email" },
    { "id": "type",     "question": "Tipo?", "kind": "single_choice", "options": ["Texto", "Número", "Sim/Não", "Data", "Período (início e fim)", "Outro"] },
    { "id": "presence", "question": "Esse campo precisa estar sempre presente?", "kind": "single_choice", "options": ["Sim, sempre obrigatório", "Pode não ter (opcional / às vezes não informado)"] },
    { "id": "backfill", "question": "Se SEMPRE obrigatório: qual valor inicial pros registros antigos? (não deixe em branco — string vazia/0 NÃO contam como 'sem valor'; pra isso, escolha a outra opção acima)", "kind": "text" }
  ]
}
```

**Interpretar a resposta de `presence`:**

- "Pode não ter" / "às vezes não informado" / qualquer variante de
  ausência → modele como `Option[T]`, registros antigos viram `None`,
  e NO `addField` use `None` como default (ou pule pra esse caminho —
  ver "Modeling decision" abaixo). **NUNCA** use `""`, `0`, `-1`, ou
  outra string/número sentinela como stand-in pra "não informado".
- "Sempre obrigatório" → tipo cru (`String`, `Int`, …), `validate`
  rejeita valor faltante/vazio na criação, e `backfill` precisa ser um
  valor real semanticamente equivalente a "informado" (ex:
  `"nao-informado@example.com"` só faz sentido se a app realmente trata
  esse literal como válido — caso contrário, o campo é opcional, não
  obrigatório com sentinela).

Se o usuário disser "pode ser vazio", "pode ficar em branco", "às vezes
não tem", "alguns não vão ter" — isso é o ramo OPCIONAL. Não é
permissão pra usar `""`.

After answers, present the high-level proposal in PT (no code) and edit
`.studio/app-contract.json` to reflect the field's user-visible impact —
typically a new arg in the relevant command UC, an updated
description, possibly a new rule (e.g., "Field X is required"). End
with `[SPEC_READY]` on its own line; Studio renders the approval card,
so never ask for proposal approval with a yes_no `\`\`\`ask`. (If the field
is purely internal — no new arg, no visible behavior change — skip the
AppContract edit, implement the field in this same turn, and end with
`[SPEC_UNCHANGED]`.) See the `app-contract` skill for the spec shape.

## Modeling decision: `Option[T]` vs default

Antes de escrever o código, decida o shape uma vez:

| Resposta do usuário | Shape do campo | Migration |
|---|---|---|
| "sempre obrigatório, antigos viram X" (X é um valor real) | `field: T` | `.addField("field", X)` |
| "pode não ter / opcional / às vezes vazio" | `field: Option[T]` | `.addField("field", Option.empty[T])` |

`Option[T]` é o jeito tipado de dizer "ausente". Empty string, zero, e
afins NÃO carregam essa semântica e contaminam toda a app
downstream (views, validações, comparações).

**A span of time is ONE interval field** (APP-CODER-AGENTS.md "A span of
time"). When the span is optional as a whole, its `addField` default is
`Option.empty` of the field's type (`Option.empty[DateInterval.Inclusive]`).
A required interval has no constant default, because its constructors
return `Either`: build each old row's span from that row's own fields in a
`.custom` step (`data-migration`). An existing start whose end follows from
a set length gains a captured `PositiveDuration` field and keeps its
start; nothing folds. An existing start gaining an end the person enters,
or a start field and an end field merging, is a fold: follow
`data-migration` and ask the user before writing it. Merging an existing
pair can lose a past edit that moved only one end.

## Application

1. **Update `shared/Entities.scala`** — add the field to the entity
   case class (use `Option[T]` if optional without default). Update
   `New<E>` to include it. Skeleton's docstring shows the shapes.
   - **If the new field is `RefTo[X]` or `Option[RefTo[X]]`**: the name
     MUST end in `Id` (e.g. `categoryId`). Add the forward accessor on
     the same case class: `def category(using db: Db): Option[Category]
     = categoryId.resolve`. The targeted entity (`Category`) also gets
     a back-ref accessor (e.g. `def <pluralOfThisEntity>`); the macro
     fails compile with the right name + suggested body if missing.
2. **Update `shared/Commands.scala`** — add the field to the args of
   any command that creates this entity, and to the patch shape of each
   edit screen that shows it (`case class TaskDetails(...) extends
   PatchShape[Task]`; an edit command never takes the field as a plain
   argument), plus `validate`
   logic (e.g. format check, length cap). Errors go in
   `shared/Errors.scala`.
3. **Update `jvm/Handlers.scala`** — if the handler builds `New<E>`,
   propagate the new field there. An edit through a patch needs no
   handler change: `EventDraft.updateEntity(args.task)` writes only the
   fields the patch carries, the new one included once the person edits it.
4. **Write the migration in `jvm/<MigrationName>.scala`** + register
   in `jvm/AppMain.scala` — see next section.
5. **Update commands that READ this entity** — if any handler depends
   on the field shape, fix it. Compile errors will flag missed sites.

## Migration (typed schema evolution)

The migration is **lazy on read** — the old log is NEVER rewritten.
The runtime applies the evolution when projecting old events into the
current shape. Versioning is derived: an entity with N registered
evolutions is at v(N+1).

Use the typed builder. Each step is a macro that checks the case
class's CURRENT shape, so typos and type mismatches fail at compile
time.

<!-- compile-check -->
```scala
// jvm/AddEmployeeEmailMigration.scala — REQUIRED field with a real default
//> using target.platform jvm
package app

import marcel.evolution.*
import java.time.LocalDate

object AddEmployeeEmailMigration extends Migration[Schema]:
  val date = LocalDate.of(2026, 5, 11)
  val slug = "add_employee_email"

  override val schemaEvolutions: List[SchemaEvolution] = List(
    evolutionFor[Employee]
      .addField("email", "not-informed@example.com")
      .build
  )
```

If the field is **optional** (user said "pode ser vazio / às vezes não
tem"), the case class is `phone: Option[String]` and the migration
backfills `None`:

<!-- compile-check -->
```scala
// jvm/AddEmployeePhoneMigration.scala — OPTIONAL field, no value for old rows
object AddEmployeePhoneMigration extends Migration[Schema]:
  val date = LocalDate.of(2026, 5, 12)
  val slug = "add_employee_phone"

  override val schemaEvolutions: List[SchemaEvolution] = List(
    evolutionFor[Employee]
      .addField("phone", Option.empty[String])
      .build
  )
```

DO NOT write `.addField("phone", "")` for an optional field — that
stores `""` (a real String) on every old row instead of `null`, and
contaminates every downstream view, validation, and comparison.

<!-- compile-check-skip: an AppMain member, which compiles only inside the AppMain object -->
```scala
// jvm/AppMain.scala
override val migrations: List[Migration[Schema]] =
  List(AddEmployeeEmailMigration)
```

Available evolution steps (all macros — type-checked against the
current case class):

| Step | Use when | Compile-time check |
|---|---|---|
| `addField(name, default)` | Adding a field with a constant default. | Field MUST exist on the case class now. `default`'s type must be a subtype of the field's. Encoder for the field's type must be summonable. |
| `removeField(name)` | Field has been deleted from the case class. | Field MUST be ABSENT from the case class now (you removed it from the case class first). |
| `renameField(from, to)` | Renaming; preserves the value. | `from` MUST be absent from the case class, `to` MUST be present. |
| `transformField[OldT](name, f)` | Type/shape change (e.g. enum→Int). | Field MUST exist; `OldT` is the value's old type (must have a `Decoder`); `f`'s return type must match the field's current type (and have an `Encoder`). |
| `custom(fn)` | Multi-field reshape that doesn't fit the typed primitives. | None — untyped escape hatch. Prefer the typed methods whenever possible. |

`name` is derived as `s"$date" + "_" + slug` and the framework sorts the
chain by that. The convention `yyyy-mm-dd_<slug>` is therefore enforced
implicitly: `LocalDate.of(...)` validates the date at the type level,
and `slug` is a lowercase identifier you choose. Lex sort by name ==
apply order across the migration chain.

## If you need cross-entity backfill or to CREATE entities

This skill is wrong. Schema evolutions only see the row being read.
For changes that need the whole `Db` (create a default Workspace and
rewire projects to point at it, attach legacy comments to a new Post,
etc.), use the **`data-migration`** skill — same
`Migration` trait, but with `run` populated alongside (or instead of)
`schemaEvolutions`.

## Don't do this

- **Use `""`, `0`, `-1`, or other sentinels as stand-ins for
  "missing".** If the concept is "may not be informed", the type is
  `Option[T]` and the migration default is `Option.empty[T]`. An empty
  string is a real value of `String` — it satisfies validations,
  appears in lists, compares equal to other empty strings, and lies to
  every reader about the row's state. When the user says "pode ser
  vazio" / "pode ficar em branco" / "alguns não têm", that's the
  optional ramp, not permission to use `""`. Same for `0` on numbers,
  `false` on booleans, epoch on dates, etc.
- **Migrate framework fields** (`id` / `createdAt` / `updatedAt`).
  They're owned by the runtime; evolutions target only user-data
  fields. The macros reject them anyway.
- **Rewrite the log.** The whole point of lazy migration is the log
  stays append-only. To backfill stored values, write a
  `transformField` step.
- **Edit a shipped migration.** Boot integrity check crashes loud if a
  recorded migration disappears from `AppMain.migrations`. To change
  behavior after ship, write a NEW migration with a new name.

## Update the Tyrian page (MANDATORY)

The new field needs to be in the page that creates/edits this entity:

1. **The form handle** in the page's Model already carries the new
   field once the command args or patch shape change — no new Model
   field needed. An edit form addresses a shape field with
   `FormPath.within[EditTaskCommand](_.task)(_.newField)` and the `*Path` controls
   (`frontend-tyrian`, "Edit forms").
2. **Msg case** for generic text or phone input (`case SetNewX(field:
   String, observation: Input.Observation)` routed through
   `m.newX.setInput(field, observation)`), if not already generic.
   Specialized controls use their own typed editing operations.
3. **Update arm**: submitting stays `m.newX.submit(viewer.actor, db,
   authContext)` — parse/validate/errors are handle-owned. Pattern is
   identical to `create-entity` — see that skill if uncertain.
4. **View** — add the matching `FormUi` control and `fieldErrors` in
   the form (see `frontend-tyrian`), render the field in
   the list (`e.email` works directly off `db.<entity>.all` — see
   `query-db`).

## app-contract.json

Adding a field usually changes `model.entities[].fields`, the create
command's ordered typed `args`, and the `fields` of each edit command's
`patch` argument. Update them during Phase 1, validate with
`marcel contract validate`, and make Scala conform in Phase 2 — see the
`app-contract` skill.

## Verification

```bash
scala-cli test . --platform jvm
scala-cli test . --platform scala-js
```

Both must pass. (`test` already compiles first.) The compile errors
across handlers/specs/pages are the migration's own checklist —
follow each one to its source and update the field.

## Closing

In NATURAL PT, describe the result: "adicionei o campo email no
funcionário; os funcionários antigos receberam
'nao-informado@example.com' como valor inicial; novos funcionários
precisam informar email ao criar."
