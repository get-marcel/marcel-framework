# Best practices

These are the practices Marcel wants every app to follow, with what enforces
each one today. The list is an aspiration: it mixes levels on purpose, from code
style to operations, and it is not exhaustive. A gap is recorded here so that
nobody mistakes it for a guarantee.

[`docs/guarantees.html`](../docs/guarantees.html) covers only what already holds.

- **Enforced:** an app made from the template follows the practice by default, and
  its author cannot skip it by forgetting. A listed gap is what can still go wrong.
- **Partly:** the compiler, the runtime or the checks cover only part of the
  practice, or only warn.
- **Not yet:** nothing requires the practice, even where the framework helps with it.

| Practice | Enforced by | Today |
| --- | --- | --- |
| **Code** | | |
| [Rich types](#rich-types) | Compiler | Partly |
| [Immutability](#immutability) | Compiler, runtime | Partly |
| [Total functions](#total-functions) | Compiler | Partly |
| [Impossible states cannot exist](#impossible-states-cannot-exist) | Compiler, runtime | Partly |
| [Impure code kept apart](#impure-code-kept-apart) | Compiler, checks | Partly |
| [Command, repository, service](#command-repository-service) | Checks, as a warning | Partly |
| **Frontend and backend** | | |
| [Typed boundaries](#typed-boundaries) | Compiler, runtime | Enforced |
| [Pure logic reused](#pure-logic-reused) | Checks | Partly |
| [Automatic state sync](#automatic-state-sync) | Runtime | Enforced |
| **Data** | | |
| [Immutable event log as the source of truth](#immutable-event-log-as-the-source-of-truth) | Runtime | Enforced |
| [Built-in audit trail](#built-in-audit-trail) | Runtime | Enforced |
| [Commands separate from queries](#commands-separate-from-queries) | Compiler | Enforced |
| [Access denied by default](#access-denied-by-default) | Compiler, runtime | Enforced |
| [Invalid data does not get in](#invalid-data-does-not-get-in) | Compiler, runtime | Enforced |
| [Nobody's edit is overwritten by accident](#nobodys-edit-is-overwritten-by-accident) | Compiler, runtime | Partly |
| **Effects and jobs** | | |
| [External effects and retries](#external-effects-and-retries) | Compiler, runtime | Enforced |
| [Jobs and events without dual writes](#jobs-and-events-without-dual-writes) | Runtime | Enforced |
| [Limits by default](#limits-by-default) | Runtime | Partly |
| **Product and tests** | | |
| [Internationalization](#internationalization) | Compiler, checks | Partly |
| [Every error teaches the fix](#every-error-teaches-the-fix) | Nothing | Not yet |
| [Every app is born observable](#every-app-is-born-observable) | Nothing | Not yet |
| [Common accessibility mistakes do not ship](#common-accessibility-mistakes-do-not-ship) | Runtime | Partly |
| [The app never breaks its own invariants](#the-app-never-breaks-its-own-invariants) | Nothing | Not yet |

**Checks** are `marcel app verify`, which inspects the compiled app, and
`marcel i18n check`. `marcel build` and `marcel deploy` run both and stop on an
error. `marcel dev` runs neither, but
`marcel dev status` lists what the second would stop.

## Code

### Rich types

- **Enforced:** a field declared as `RefTo[Customer]` accepts only a reference to a
  customer. The framework also offers types such as `Email` and `NonEmptyString`
  ([source](shared/values/)).
- **Gap:** an entity field can be a plain `String` or `Int`, with no error or
  warning. That includes a reference, such as `customerId: String`.

### Immutability

- **Enforced:** an effect port that declares a `var` does not compile
  ([source](shared/macros/EffectMacro.scala)). The runtime refuses to change an
  entity declared as an immutable record, except in a data migration.
- **Gap:** `var` and mutable collections compile in the rest of an app.

### Total functions

Partial functions are sometimes the clearest choice, so the goal is not to ban
them everywhere.

- **Enforced:** a `match` that misses an enum case does not compile, because the
  app template turns warnings into errors
  ([source](app-project/project.scala.template)).
- **Gap:** `.get`, `.head`, `throw` and `asInstanceOf` compile.

### Impossible states cannot exist

The types leave no way to write a contradictory state, such as a paid order
without a payment date.

- **Enforced:** when an app declares a workflow, the runtime refuses an illegal
  transition on every write path ([source](shared/write/Writer.scala)).
- **Gap:** two fields that contradict each other, such as `paid: Boolean` and
  `paidAt: Option[Instant]`, compile without a warning.

### Impure code kept apart

- **Enforced:** pure code that calls an effect port does not compile
  ([source](shared/effects/effectCapabilities.scala)). The checks block direct
  network, disk, clock and randomness calls in most handlers
  ([source](../marcel-cli/inspection/rules/EffectBoundaryRule.scala)), and browser
  APIs in page code
  ([source](../marcel-cli/inspection/rules/FrontendBoundary.scala)).
- **Gap:** the handler check does not cover external queries. In other handlers, it
  follows their calls and knows a fixed list of APIs, so it misses a function no
  handler calls and a library outside the list.

### Command, repository, service

- **Enforced:** the checks warn about a domain write in `jvm/` outside a service, but
  only when the app already has one. They skip data migrations, and the warning does
  not block ([source](../marcel-cli/inspection/rules/DomainWriteRule.scala)).
- **Gap:** nothing checks repositories. The full rule is only guidance, in
  the [`db-aggregates`](.skeleton/.agents/skills/db-aggregates/SKILL.md) skill.

## Frontend and backend

### Typed boundaries

- **Enforced:** a command or query compiles only when its types have a codec, and
  both sides use the same types. The server decodes and validates the arguments it
  receives.
- **Enforced:** a page left open across a deploy never loses what it sends. A command
  that its new version cannot read whole is refused, and the person is asked to
  reload ([source](jvm/handlers/ArgsSender.scala)).
- **Enforced:** when a form or an action is refused for fields and the page shows
  none of them, the person sees a notice ([source](js/page/FieldRefusals.scala)). If
  the command changed the refusal (`whenRejectedShows`), its message joins the form's
  general errors instead.
- **Gap:** nothing notices a page that leaves out a form's other errors, or an
  action's.
- **Gap:** a field that keeps its name and type but changes meaning is still read.

### Pure logic reused

- **Enforced:** the checks require entities, enums, commands, queries and
  workflows to be declared once, under `shared/`
  ([source](../marcel-cli/inspection/SourceRootOwnership.scala)).
- **Gap:** nothing notices a business rule written twice, once for each side.

### Automatic state sync

- **Enforced:** the runtime sends changes to connected clients and keeps their
  local copy current ([source](shared/sync/ClientSync.scala)). Apps do not write
  this part.

## Data

### Immutable event log as the source of truth

- **Enforced:** every durable write enters the log as a new event, and state is
  computed from the log ([source](jvm/runtime/store/EventStore.scala)). Apps have
  no other way to write a durable entity.
- **Cost:** erasing personal data from an immutable log is an open question.

### Built-in audit trail

- **Enforced:** the log keeps each command that is accepted, or refused by its
  handler or by a rule, with its author, arguments and time. Arguments of a
  sensitive type are redacted.
- **Gap:** a command refused at another point, such as when its file upload fails, is
  not in the log.
- **Out of scope:** `@ephemeral` entities. A command that changes only their rows is
  not in the log, and neither are the rows, except those a data migration writes.

### Commands separate from queries

- **Enforced:** commands and queries are different types. A command returns events,
  and a query has no way to write app state.
- **Out of scope:** full CQRS, with separate models for reading and writing.
  [Martin Fowler](https://martinfowler.com/bliki/CQRS.html) warns that it adds risky
  complexity to most systems.

### Access denied by default

- **Enforced:** with the exhaustive declarations every new app starts with, an
  entity without a read rule or a write rule does not compile. Each command and
  query also states who may use it. The server applies the rules.
- **Gap:** a rule that is too open still compiles.
- **Reference:** [OWASP Top 10](https://owasp.org/www-project-top-ten/).

### Invalid data does not get in

- **Enforced:** every new write passes validation, unique keys and
  [invariants](shared/rules/Invariants.scala) before it enters the log, one
  transaction at a time. With the exhaustive declaration every new app starts with,
  each entity declares its invariants or says it has none.
- **Gap:** the framework cannot guess a rule. If an app says that stock has no
  invariant, negative stock gets in.

### Nobody's edit is overwritten by accident

Two people open the same record, and the second save must not erase the first
without anyone having decided that it may.

- **Enforced:** a command that writes what a person typed to a row that may exist
  says what happens when someone else changed it meanwhile: refuse with a message,
  or overwrite ([source](shared/entity/ConflictDecision.scala)). With a `Patch` it
  does not compile without that answer; with plain arguments `marcel build` refuses
  it. Each form remembers when it showed each value, and the server compares that
  with the log. A field the person left alone takes the newer value.
- **Enforced:** on a refusal, the runtime shows the message and the form marks each
  field with its current value. For a reference or a JSON value it says only that it
  changed; the page names the new one.
- **Gap:** for plain arguments the comparison needs the argument and the entity field
  to have the same name, and a deleted row is noticed only through its unique keys,
  among the first 1,000 deletions after the form showed the row. A page that applies a person's pick with `setValue`
  instead of `chooseValue` hides an earlier change, and a command sent without a form,
  such as a button or a job, overwrites.

## Effects and jobs

### External effects and retries

- **Enforced:** a command that calls a port method declared as a write does not
  compile. A write that must not repeat, such as a charge, runs only in a tracked
  effect ([source](shared/effects/effectCapabilities.scala)). By default the runtime
  makes up to 8 attempts, with growing delays
  ([source](jvm/effects/RetryPolicy.scala)). When it cannot tell whether a write
  that must not repeat arrived, it tries again only if the effect declares that the
  provider accepts an idempotency key. Otherwise the effect waits for a lookup or a
  person.
- **Gap:** whoever writes a port declares whether each method reads or writes. A
  write declared as a read compiles. Only the checks in
  [Impure code kept apart](#impure-code-kept-apart) catch a write made without a port.

### Jobs and events without dual writes

- **Enforced:** a data change and the job it requests enter the same log in the same
  transaction. Event sourcing is a known alternative to the
  [transactional outbox](https://microservices.io/patterns/data/transactional-outbox.html).
- **Limit:** the request is stored once, but an external service can receive a call
  more than once when the write is declared as safe to repeat, or when the effect
  declares that the provider accepts an idempotency key.

### Limits by default

Time, size and rate limits apply without the app's author having to remember them.

- **Enforced:** a command answers within 30 seconds, even if only to say that its
  outcome is unknown. Effects and jobs have a maximum number of attempts. Sign-in and
  password-reset requests have rate limits, and webhook bodies have a size limit.
  JSON that a client sends can nest at most 256 levels deep, and a stored event 1,000.
- **Gap:** time and rate limits do not yet cover all app code. In an HTTP port that
  an app writes, the timeout is only guidance.
- **Limit:** the runtime can stop waiting for code that hangs, but it cannot kill it.
- **Reference:**
  [OWASP API4:2023](https://api-security.owasp.org/editions/2023/en/0xa4-unrestricted-resource-consumption/).

## Product and tests

### Internationalization

- **Enforced:** translatable text is declared in the `app.Copy` catalog, and
  framework error messages do not accept loose text
  ([source](shared/i18n/CopyMacro.scala)). The checks block an app with a text that
  is missing, untranslated or translated from older English in a language the app
  declares ([source](../marcel-cli/i18n/AppCatalogs.scala)).
- **Gap:** `text("Save")` written directly in a page passes. English copied into a
  translation passes too.

### Every error teaches the fix

An error that reaches a coding agent is clear, arrives early and points to one
correct way to solve the problem.

- **Today:** many errors do this. Calling an external write in the wrong place, for
  example, names the right place.
- **Gap:** nothing requires it of a new message. The hint of a check's finding is
  optional ([source](../marcel-cli/report/diagnostics.scala)), and the error for a
  missing read rule names the entity but not the fix.

### Every app is born observable

The framework provides the connection points, so adding a monitoring or analytics
tool takes almost no work. One is technical: latency, errors and request traces,
through [OpenTelemetry](https://opentelemetry.io/docs/what-is-opentelemetry/). The
other is about the product: domain events, sent with only their name, time and user
ID unless the app releases another field.

- **Today:** the runtime logs each request with an ID and its duration
  ([source](jvm/server/HttpRequestLogging.scala)) and keeps recent failures in
  memory. Events record what caused them.
- **Gap:** neither connection point exists.
- **Out of scope:** storing and querying the data.

### Common accessibility mistakes do not ship

An icon-only button without a name, a field without a label or an image without a
description does not reach the person using the app. This does not promise that every
app is accessible: according to the
[W3C](https://www.w3.org/WAI/test-evaluate/), no tool alone can determine that.

- **Today:** the framework's components carry ARIA attributes, one of its tests
  checks theme contrast ([source](test/ThemeContrastSpec.scala)), and the app skills
  list a minimum to follow. The runtime keeps the keyboard focus when a form
  submits or is refused, and when the focused button leaves the page
  ([source](js/shell/PageFocus.scala)).
- **Gap:** an icon-only button without a name compiles and passes the checks.

### The app never breaks its own invariants

Property-based tests try to break the app with generated sequences of commands,
failures and retries. Four properties hold for any app, whatever its rules:

1. Nobody receives data that a read rule denies.
2. Rebuilding state from the log gives the same result.
3. Repeating a job does not duplicate its effect.
4. No sequence of commands brings the app down.

- **Today:** the framework uses ScalaCheck in some of its own tests
  ([source](test/ProjectionRoundtripPbtSpec.scala)). `marcel build` runs the app's
  tests, including scenarios in the
  [simulator](jvm/simulator/MarcelSimulator.scala). For the fourth property, endless
  recursion or a class that cannot initialize in app code fails that run, not the
  process ([source](shared/core/AppCodeFailure.scala)).
- **Gap:** no generated sequence runs against an app. For business rules, such tests
  are only as good as the invariants the app declares.
