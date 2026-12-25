---
name: quality-code-review
description: "Review a branch, pull request, commit range, or working-tree diff solely for code quality: correctness, module depth, domain modeling, dependency handling, clarity, naming, and maintainability. Use when the user asks for a quality review, maintainability review, design review of changed code, or critique of implementation quality; do not assess product-spec completeness."
---

# Quality Code Review

Review changed code for whether it is correct, understandable, and easy to evolve. This is not a spec-compliance review and not a codebase-wide architecture scan. Follow the consequences of the change far enough beyond the diff to judge its quality.

## Review contract

- Findings are the output. Report only issues the author would reasonably act on.
- Every finding needs evidence in the code, a concrete consequence, and the smallest credible improvement direction.
- Project instructions override this baseline. Treat local architecture and domain vocabulary as authoritative.
- Review the change, not the entire repository. Report a pre-existing issue only when the change depends on it, makes it worse, or makes the changed behavior unsafe.
- Skip formatting, import order, and other mechanical style preferences.
- Do not grade spec coverage, feature completeness, or whether the product decision was wise.
- Do the entire review in the current agent, sequentially. Do not delegate any review lens to a subagent.

## 1. Pin the review scope

Honor the user's explicit scope: pull request, commit, branch, tag, range, staged changes, unstaged changes, or named files.

For a branch or fixed point, resolve it and read the merge-base diff. For a working-tree review, read both staged and unstaged changes. Include an untracked file only when it belongs to the requested change.

If the user asked to review "the changes" and no scope can be inferred safely, ask for the fixed point. Stop early on a bad reference or empty diff.

The scope is complete when every changed file and commit in the requested range is accounted for.

## 2. Load the project's rules and language

Read the repository-level instructions and the nearest nested instructions for every changed area. Read relevant `AGENTS.md`, `CLAUDE.md`, `CONTRIBUTING.md`, coding standards, domain glossaries, and ADRs.

Extract only rules that bear on the changed code. Repository rules win over this skill, including terminology. Where the repository is silent, apply this skill's rules as engineering judgement rather than local law.

Build a **rule ledger** from those instructions: for every changed area, record the applicable MUST/NEVER rules and the changed files or symbols they govern. Do not leave a rule as background context; make it a criterion you will explicitly apply during review.

This step is complete when every changed file and materially changed symbol is assigned its applicable project rules and domain terms.

## 3. Inspect code only — absolute execution ban

Read the diff and the complete changed files. Read callers, callees, types, persistence code, and sibling implementations only when they clarify the changed code's behavior or design.

**NEVER execute project code or project tooling. NEVER run tests, linters, formatters, typecheckers, compilers, builds, generators, servers, package scripts, database commands, benchmarks, or application CLIs.** Do not install dependencies. Do not modify files. This is a static reading review. This prohibition has no exceptions inside this skill: when reading cannot resolve a question, report the uncertainty instead of executing anything.

Reconstruct the implementation's intended behavior from the code, types, comments, and change description. Use an issue or spec only to understand terminology and intent; do not review completeness against it.

Build a **change-shape ledger** containing every introduced or materially changed system boundary or protocol path; domain term; helper, mapper, wrapper, interface, or public type; external dependency construction; structured-data parser; human-readable renderer; code comment; and durable-document paragraph. Assign each item to an owning module and a review lens.

At each transport boundary, distinguish parsing, authentication, domain invocation, and response shaping from policy, dependency orchestration, sequencing, concurrency control, identity construction, configuration choice, or other owned behavior. Inventory every side effect: anything beyond boundary work needs an explicit owner in the invoked operation or shared boundary machinery.

This step is complete when every changed behavior can be explained from the code in terms of inputs, outputs, state changes, failure modes, affected callers, and its owning module, and every change-shape ledger item has a lens assigned.

## 4. Review sequentially through the project rules and four quality lenses

Use the same agent for every lens, in this order. Finish one lens across the entire change before starting the next.

### 0. Project-rule conformance

Apply the rule ledger to every changed file and materially changed symbol before the general quality lenses. Record evidence for each apparent violation so it survives later prioritization.

Do not treat neighboring code as evidence that a pattern is accepted. Existing code may predate the rule or be known debt. New code that repeats or expands a violation is in scope, and a project instruction to refactor nearby violations applies when the repair is bounded.

Existing review comments are inputs for deduplication only. Do not infer that unmentioned code is sound, even when another review gives the change an overall positive assessment.

### A. Correctness

Trace each changed path from accepted input to observable outcome. Flag concrete ways the code can produce the wrong result or corrupt its own state.

- Require every state transition to preserve the module's invariants. Flag a transition that can create a state another branch cannot handle.
- Require multi-step writes to define what happens after each partial failure. Flag a path that can persist half of one logical operation.
- Require ordering assumptions to be explicit in the code or type. Flag code whose result changes with iteration order, callback timing, retries, or concurrent access when no such variation is intended.
- Require retry and replay paths to avoid repeating irreversible effects. Flag external work that can run twice or persisted work that can be applied twice.
- Require resources to be acquired, transferred, and released on every exit path. Flag leaked handles, abandoned locks, and cleanup that success alone performs.
- Require expected failures to remain distinguishable from success and from programmer failure. Flag swallowed errors, fallback values that impersonate success, and exceptions callers are expected to recover from.
- Require each branch to handle every state admitted by its input type. Flag default branches and non-exhaustive conditionals that hide a legitimate case.
- Require calculations to preserve units, bounds, nullability, precision, and empty/non-empty assumptions. Flag conversions that silently weaken those guarantees.

Do not report a merely possible bug. Show the reachable input, state, or ordering that activates it and the incorrect outcome it causes.

### B. Module depth and locality

A module is deep when callers receive substantial behavior through a small interface. A module is shallow when callers must understand or coordinate nearly as much complexity as the implementation contains.

The **interface** is every fact a caller must know to use the module correctly: entry points, parameters, return variants, invariants, call ordering, configuration, error modes, state ownership, and meaningful performance constraints. Judge depth against that full burden, not by counting public methods or implementation lines.

For every module materially changed by the diff:

1. Inventory the burden exposed to callers: flags, option bags, setup steps, ordering rules, intermediate states, transport or storage concepts, configuration, and error cases.
2. Inventory the behavior hidden inside: policy, validation, sequencing, state transitions, recovery, conversion, persistence coordination, and external integration.
3. Compare the two. Require the implementation to hide meaningfully more complexity than its interface makes callers learn.
4. Trace repeated caller work. If several callers assemble the same values, perform the same sequence, interpret the same result, or enforce the same rule, require that knowledge to move behind the owning module's interface.
5. Apply the deletion test. Imagine removing the module:
   - If its complexity would spread into several callers, the module provides locality and earns its existence.
   - If callers would become equally clear or clearer with little new logic, the module is a pass-through and should be removed or deepened.

Apply the deletion test at function and type level too. A new helper, mapper, wrapper, or conversion must hide policy, enforce an invariant, centralize real boundary volatility, or materially simplify its caller. If it only mirrors a union, renames fields, or forwards values, remove it or identify the concrete burden it centralizes.

For a helper with generic semantics, search for equivalent behavior before deciding its location. Reuse the canonical owner when one exists; otherwise keep a one-off operation local or inline unless extraction materially clarifies the domain operation.

Flag these concrete failures:

- **Leaky interface:** callers must know storage schemas, wire formats, framework lifecycle, internal ordering, or configuration that the module could own.
- **Caller orchestration:** callers invoke several low-level operations in a mandatory sequence to accomplish one domain action.
- **Pass-through module:** a wrapper renames or forwards operations while hiding no policy, volatility, or complexity.
- **Fragmented knowledge:** one domain rule is split across helpers or files, forcing a maintainer to reconstruct it by navigation.
- **Parameter burden:** callers repeatedly supply values the module can derive, or choose flags that expose an internal decision tree.
- **Mirrored interface:** the module reproduces the underlying dependency's surface instead of presenting the domain operation callers need.
- **Hypothetical abstraction:** an interface, adapter, hook, or strategy represents no current variation and creates another concept callers must understand.
- **Scattered change:** one logical behavior requires coordinated edits across modules because no owner concentrates it.

Do not equate more layers with more depth. Splitting implementation into small files, helpers, or wrappers improves quality only when the caller-facing burden shrinks or knowledge becomes more local. A thin forwarding layer is shallower, not deeper, merely because it has an interface.

Do not demand that every module become large. A small function can be deep when its simple interface hides a non-trivial invariant or decision. Depth means leverage per unit of interface, not lines of code.

A module-depth finding must identify the exact burden placed on callers, the behavior that should be hidden or concentrated, and the callers or files currently forced to carry it.

### C. Domain modeling and dependencies

Require the code's types and dependency flow to make invalid usage difficult.

- Replace a primitive with a domain type when two values of the same primitive can be confused, when construction has invariants, or when units matter.
- Replace fixed-value strings with an enum, union, or equivalent closed type. Flag scattered literal comparisons that separately reconstruct the value set.
- Replace boolean-plus-optional-field combinations with explicit variants when only some combinations are legal.
- Make a field optional only when absence is a real domain state. Flag optionality used to avoid constructing a complete value.
- Keep values that change together in one type. Flag parallel parameters or collections whose correspondence exists only by convention.
- Parse untrusted data once at the system edge. Flag raw external values passed inward and rechecked by business logic.
- Parse structured content with the parser for that format or a library-provided structured representation. Regex or manual string extraction requires concrete evidence that no proportionate structured parser is available.
- For every introduced domain or lifecycle term, state the single concept it denotes and compare that meaning across types, methods, protocol paths, persistence keys, and documentation. Qualify a word reused for distinct states, locations, or operations.
- Put canonical write behavior and domain policy with the module that owns the state. Flag callers that directly reproduce those decisions.
- Declare I/O dependencies in the function or module's construction. Flag business logic that discovers concrete clients, stores, clocks, or configuration through hidden global access.
- When code constructs an SDK client, transport, parser, or integration configuration, search for the existing owner and compare lifecycle, authority, and operational semantics before admitting another construction path.
- Keep transport code limited to parsing, invoking domain behavior, and shaping the response. Flag domain decisions embedded in routes, controllers, handlers, or framework callbacks.
- Review changed HTTP contracts as interfaces: identify the resource and state transition each path represents, and flag action-shaped or implementation-shaped paths when standard resource operations can express the behavior more clearly.
- Represent expected failure in the return model when a caller can sensibly handle it. Reserve thrown failure for broken invariants and corrupted state.
- For every function that renders a typed failure or domain value as prose, identify its human audience and final presentation boundary. Intermediate clients and services should preserve structured facts instead of attaching prose with no distinct consumer.
- Introduce an abstraction only for real variation. One implementation plus an imagined future replacement does not justify another interface.

Name the illegal state, confused values, hidden dependency, or duplicated policy precisely. Do not recommend a type or abstraction without showing what mistake it prevents.

### D. Clarity, naming, and simplicity

Require names to carry the domain meaning needed at their use site.

- Give every important identifier a domain noun. Prefer `requestedLoginMethods` over `methods`, `pendingReviewByTurnId` over `byId`, and `appRecord` over `record`.
- Name booleans and boolean-returning functions as questions beginning with `is`, `has`, `should`, `can`, or `was`. Reject bare names such as `valid`, `ready`, `available`, or `check` when `true` is ambiguous.
- Reject abbreviations outside tiny, obvious scopes. Prefer the full domain term over `rec`, `ctx`, `cfg`, or a one-letter name.
- Reject bare adjectives and participles that omit what they describe: `requested`, `available`, `applied`, `current`, and `pending` need their domain noun.
- Require collection names to be plural and mappings to reveal their key when that fact matters: `ordersByCustomerId`, not `lookup` or `map`.
- Name functions for the result they compute or the domain effect they perform. Reject vague verbs such as `process`, `handle`, `manage`, `do`, or `update` when the code performs a more specific operation.
- Use the repository's domain glossary. Reject implementation vocabulary where a stable domain concept exists.
- Prefer a longer precise name to a shorter ambiguous one. Name length is not a defect; repeated mental decoding is.
- Keep short names only where scope is a line or two and meaning is immediately visible, such as a tiny lambda.

Then require the implementation to tell its story directly:

- State each materially changed function's happy path and distinct failure paths in order. If nested callbacks, combinators, or local translations make that sequence hard to state directly, flatten the flow or extract domain-named operations with coherent failure boundaries.
- Remove comments that narrate the code. Improve names, types, and structure until the code carries the explanation.
- Keep a comment only for an external constraint or non-obvious reason the code cannot express, and keep it brief.
- Collapse duplicated behavior into one owner when the copies must remain semantically identical.
- Remove wrappers, helpers, flags, and branches that add navigation without hiding a real decision.
- Prefer direct control flow when abstraction obscures the state transition or failure path.
- Reject clever compression that saves lines while increasing the knowledge needed to verify the behavior.

Review every added or expanded code comment independently of its surrounding implementation. Classify it as an external constraint, an otherwise inexpressible reason, narration, or change history; admit only the categories the project permits. Review durable documentation separately for current architecture and enduring constraints rather than change chronology or recent motivation.

A naming finding must explain the ambiguity at a real use site: what two meanings are plausible, what domain distinction is hidden, or how the current name makes misuse likely. Do not submit a rename based only on taste.

Each lens is complete when every changed behavior and every assigned change-shape ledger item has been considered under that lens and every surviving concern has concrete evidence.

## 5. Admit only actionable findings

Before including a finding, require all of the following:

1. **Location** — the smallest useful file and line range.
2. **Evidence** — what the code does, including the relevant caller or failure path when needed.
3. **Consequence** — a concrete bug, invalid state, caller burden, misleading interface, or maintenance cost.
4. **Principle** — the project rule or quality rule it conflicts with.
5. **Direction** — a bounded improvement, without designing an unrelated rewrite.

Reject findings that rely only on taste, hypothetical scale, an imagined future requirement, or a smell label without a demonstrated consequence. Resolve uncertainty by reading more relevant code. If the code cannot resolve it, state the assumption and lower the confidence rather than presenting speculation as fact.

A direct violation of an applicable project rule is actionable when it creates a misplaced responsibility, additional change site, inconsistent behavior, or knowledge that must be reconstructed across layers. It does not need to produce an immediate runtime bug.

Rank admitted findings:

- **P0 — Critical:** data loss, security exposure, irreversible corruption, or broadly broken behavior.
- **P1 — High:** likely correctness failure or a design flaw that makes the changed behavior unsafe to evolve.
- **P2 — Medium:** concrete modeling, module-depth, clarity, or maintainability problem with a bounded repair.
- **P3 — Low:** worthwhile local improvement with modest impact. Use sparingly.

## 6. Report

Lead with findings, ordered by priority and then by causal importance. Use this shape:

```text
[P1] Short imperative title — path/to/file.ext:line
The code does X under Y. That causes Z because ... . This conflicts with
<project rule or quality rule>. Improve it by <bounded direction>.
Confidence: high | medium
```

Keep one root cause in one finding even when it affects several files. Cite the primary location and name the other affected paths in the explanation.

After the findings, add:

- **Systemic themes** — only patterns supported by at least two findings; explain the shared root cause in a few sentences.
- **Assessment** — one short paragraph stating the overall quality risk and which lens drove it.

If there are no findings, say so plainly and name any residual uncertainty from static reading. Do not invent findings to fill the report, and do not bury real findings under praise or a walkthrough of the diff.
