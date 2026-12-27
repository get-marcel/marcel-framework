# Marcel Framework — local docs

A static, multi-page documentation site for the Marcel Framework, written for a
developer meeting the framework for the first time. Open `docs/index.html` in a
browser and navigate freely — pure HTML + JS, no backend, no build step, works
over `file://` (nothing uses `fetch`).

## Structure

```
docs/
  index.html               # 0000 Overview — the one mental model + card grid
  bookit-example.html      # 0001 BookIt, the running example
  data-model.html          # 0002 Entities, record kinds, primitives, time, refs
  reads.html               # 0003 Db, the typed read view + repositories
  commands.html            # 0004 CommandSpec, handlers, the pipeline, errors
  writer-rules.html        # 0005 Validation ladder, workflows, invariants
  authorization.html       # 0006 Public entry points, read/write policy, @ownedBy, scopes
  effects.html             # 0007 Ports, tracked effects, AppEvents, scheduling
  frontend.html            # 0008 Tyrian, auth tiers, form handles
  server-queries.html      # 0009 Live queries and ServerQuery
  i18n.html                # 0010 English source, Portuguese app: catalogs, Message, fmt
  agent-environment.html   # 0011 Prompt, skills, AppContract, app scaffold/verify
  file-map.html            # 0012 Where does X go + AppMain wiring
  guarantees.html          # 0013 The guarantees, in one list
  assets/style.css         # shared tokens/theme (light+dark via prefers-color-scheme)
  assets/docs.js           # sidebar/prev-next/mobile nav + Scala highlighter + anchors
```

## Conventions (for whoever updates this — human or agent)

- **Pages are the source of truth.** Edit the HTML directly. (The site was
  originally split from a single-file guide by a one-shot script; that script is
  gone from the loop — don't look for a generator.)
- **Navigation lives in ONE place**: the `NAV` array at the top of
  `assets/docs.js`. Adding/renaming/reordering a page means editing `NAV` and
  nothing else — the sidebar, mobile nav, and prev/next footers derive from it.
- **Fact-check before writing.** Every API shape must match
  `framework/APP-CODER-AGENTS.md`, the API cheat-sheet (`framework/API-CHEATSHEET.md` and
  its `framework/api-cheatsheet/` area files), and the skeleton skills
  (`framework/.skeleton/.agents/skills/*/SKILL.md`). The framework is
  pre-release and breaks freely — when it changes, these docs are wrong until
  someone updates them. Prefer deleting a stale claim over leaving it.
- **BookIt is the running example** (public barbershop booking, contact-mediated
  customer changes, authenticated owner, no-double-booking invariant). Thread new
  features through it when possible; use clearly-marked "Side quest" asides for
  features BookIt doesn't naturally have.
- **Audience**: a first-time framework user who knows mainstream tech. Be
  generous with analogies (Kafka/git for the log, Postgres RLS for the write
  policy, terraform plan for app scaffold, React Query for optimisticHint…),
  and caveat where an analogy would mislead.
- **Recurring components**: `aside.does` ("The framework does"),
  `aside.refuses` ("Refused at compile/boot"), `aside.side` ("Side quest"),
  `aside.analogy` ("If you know…"), `figure.code` with a filename
  `figcaption`, `figure.diagram` with inline theme-aware SVG
  (`currentColor` + `var(--accent)`/`var(--amber)`).
- **Scala code blocks**: `<pre><code class="scala">…</code></pre>` —
  highlighted client-side by `docs.js`. Escape `<`/`>` if they ever appear.
- **The offset numbers (0000–0013)** are the visual identity (append-only log
  motif). If you insert a page, renumber the chips (`.off` in each page's h2,
  `NAV`, and the index cards) so the sequence stays monotonic.
- **Language**: everything in English, matching the repo convention.

## Decision records

`docs/adr/` holds architecture decision records: the lasting rationale for
choices that are hard to reverse and would surprise a reader without context.

- Name each record `NNNN-slug.md` with this repository's next sequential number,
  from `0004` on; `0002` is not used here. Start it with
  `status` frontmatter: `proposed`, `accepted`, or `superseded by ADR NNNN`.
- Write the decision and its reasons in prose, adding sections only where they
  help. Implementation detail belongs in code and the owning documentation.
- An accepted record changes only to record a later approved decision: amend it
  in the PR that records that decision, or supersede it with a new record.
- Glossary terms live in the Vocabulary section of the root `AGENTS.md`.
  Records and pages use those terms instead of redefining them.
- A visual companion, such as `docs/app-access-model.html` for ADR 0001, is a
  standalone page in `docs/`, next to the `docs/adr/` directory. It stays out of the numbered guide and `NAV`, and it changes in the
  same PR as its record.

## Automated sync

A scheduled agent (a Claude Code routine, or any equivalent cron) runs against
this repo and proposes docs updates for framework changes that landed since the
last sync. Everything it needs is here — the routine's own prompt is only a
pointer to this section.

### The watermark: `docs/.docs-sync-state.json`

```json
{
  "lastSyncedSha": "<full sha>",
  "lastSyncedAt": "<commit date, ISO 8601>",
  "lastSyncedSubject": "<commit subject>",
  "lastPr": null
}
```

`lastSyncedSha` is the last commit on `main` whose docs impact was *reviewed*
(not merely "seen"). The scan window is always `lastSyncedSha..HEAD`.

Two rules keep it honest:

- **Only a docs-sync PR advances it.** The bump is a hunk of that PR, so the
  watermark moves when the PR merges and not before. A PR you close without
  merging leaves the window open, and the next run re-proposes.
- **A no-drift run writes nothing.** No commit, no PR, no bump. The window just
  grows until the next real change — which costs a slightly larger `git log` and
  nothing else. Never advance the watermark to "mark work as skipped".

Result: the window is exactly "framework changes a human hasn't accepted docs
for yet", and it survives a missed run, a paused schedule, or a rejected PR.
Wall-clock heuristics (`--since="24 hours"`) have none of those properties.

### What the run does

1. Read `lastSyncedSha` from `docs/.docs-sync-state.json`. If the file is
   missing or the SHA is unreachable (history rewritten), fall back to
   `HEAD~30` and say so in the PR body.
2. `git log --oneline <lastSyncedSha>..HEAD -- framework/` plus the diff of the
   watched paths below. Ignore commits touching only `docs/`.
3. For each change that alters a surface these pages describe, update the page
   the map points at. Follow the conventions above — especially **fact-check
   every API shape** against `framework/APP-CODER-AGENTS.md`, the `framework/api-cheatsheet/`
   area files and the relevant skill before writing. A commit message is a hint, not a
   source: read the diff.
4. Bump `lastSyncedSha`/`lastSyncedAt`/`lastSyncedSubject` to `HEAD`.
5. Open **one** PR, `docs: sync <shortSha>`, whose body is a table of
   commit → page(s) → what changed. Push to a branch, never to `main`.
6. If nothing relevant changed, stop with "no docs drift" and leave the tree
   clean.

### Watched paths → pages

The `framework/` tree is the surface these docs describe. Changes elsewhere
only matter when they change what an app author sees.

The `marcel-cli/` rows and the root `AGENTS.md` sit outside `framework/`, so
step 2's `git log ... -- framework/` is a starting point, not
the whole scan. Diff every path in the table below.

| Path | Page(s) |
| --- | --- |
| `framework/APP-CODER-AGENTS.md`, `framework/API-CHEATSHEET.md`, `framework/api-cheatsheet/`, `framework/guidance/`, `framework/contract/`, `framework/.skeleton/.agents/skills/` | `agent-environment.html` — and treat it as a **tripwire**: these restate the whole API, so a diff here often means some other page is stale too |
| `marcel-cli/{commands,compile,contract,inspection,drift,scaffold,workspace}/` | `agent-environment.html` — the CLI owns `marcel contract validate`/`marcel app scaffold`/`marcel app verify`, so a change to what scaffold writes, materializes, or gates is app-author-visible even though it lives outside `framework/` |
| `framework/shared/entity/{MarcelEntity*,entityExt,EntitySchemaCheck,refResolve}`, `framework/shared/macros/{MarcelEntity*,ReverseRef*}`, `framework/shared/policy/EntityRecordPolicy`, `framework/shared/values/domainPrimitives`, `framework/shared/core/{ids,AppTime}`, `framework/shared/codec/UuidV7Derivation`, `framework/shared/write/ReverseRef*`, `framework/shared/sync/TempidSubstitution`, `framework/shared/rules/TemporalRules`, `framework/shared/evolution/{Migration*,migrations}`, `framework/shared/macros/Migration*` | `data-model.html` |
| `framework/shared/macros/{TypedDb*,PageTiersMacro}`, `framework/shared/read/{TypedDb*,queries,QuerySpec,Slice}`, `framework/shared/write/Projection`, `framework/shared/policy/{ReadPredicate,pageTier}` | `reads.html` |
| `framework/jvm/handlers/{CommandHandler,HandlersConvention*}`, `framework/jvm/runtime/Runtime`, `framework/jvm/boot/MarcelRuntime`, `framework/jvm/server/OperationErrors`, `framework/shared/macros/EventDraftMacro`, `framework/shared/events/` | `commands.html` |
| `framework/shared/forms/validation`, `framework/shared/write/WriteValidation`, `framework/shared/rules/{WriteConstraints,Invariants*,workflow,Workflow*}`, `framework/shared/macros/{Invariants*,Workflow*}`, `framework/shared/entity/{Uniqueness,Cascade}` | `writer-rules.html` |
| `framework/shared/policy/{access,ReadPolicy,writePolicy,PermissionScopes,ScopeGrant}`, `framework/shared/macros/{ReadRulesMacro,WriteRulesMacro,SensitiveArgFields*}`, `framework/shared/codec/SensitiveArgFields*`, `framework/shared/values/SensitiveValue`, `framework/shared/entity/{User,Users}`, `framework/jvm/auth/` | `authorization.html` |
| `framework/shared/appaccess/`, `framework/jvm/appaccess/` | `authorization.html` (membership and entry) and `app-access-model.html`; a decision change also amends `adr/0001-app-access-model.md` |
| `framework/shared/core/Effect*`, `framework/shared/effects/Effect*`, `framework/shared/jobs/Effect*`, `framework/shared/macros/Effect*`, `framework/shared/{effects/,jobs/}`, `framework/jvm/{effects/,jobs/,webhooks/}`, `framework/jvm/runtime/store/ShipQueue` | `effects.html` |
| `framework/js/`, `framework/.skeleton/.agents/skills/frontend-tyrian/`, `framework/shared/schema/SchemaForm`, `framework/shared/async/Optimistic`, `framework/shared/routes/urlRoutes`, `framework/shared/macros/RoutesMacro` | `frontend.html` |
| `framework/jvm/handlers/{ServerQueryHandler,LiveQueryHandler}.scala`, `framework/shared/read/{QuerySpec,LiveQuerySpec}.scala`, `framework/js/page/Live.scala` | `server-queries.html` |
| `framework/shared/i18n/`, `framework/js/i18n/i18n.scala` + `ClientI18nMacro.scala`, `framework/jvm/i18n/I18nCatalogs.scala`, `framework/jvm/resources/marcel-i18n/`, `marcel-cli/i18n/`, `framework/.skeleton/.agents/skills/i18n/` | `i18n.html` — and a tripwire for `commands.html` (`OperationError`'s message), `effects.html` (email bodies) and `frontend.html` (page copy) |
| `framework/.skeleton/` layout, `framework/jvm/boot/MarcelApp.scala`, `framework/jvm/server/AppRunner.scala`, `build.sbt` | `file-map.html` |
| `framework/jvm/runtime/store/{EventStore,S3EventLog}.scala`, `framework/jvm/runtime/ReplayedLog.scala`, `framework/shared/write/Projection.scala`, `framework/shared/codec/Codecs.scala`, `framework/shared/evolution/migrations.scala`, the founding principles in `AGENTS.md` | `guarantees.html` |
| Anything that breaks the barbershop example (an API it uses, a rule it demonstrates) | `bookit-example.html` |
| A change to the core mental model — new top-level concept, a concept removed | `index.html` (+ renumber the `0000–0013` chips and `NAV` if a page is added) |

`framework/version.txt` is the catch-all tripwire. Repo policy (and CI) says
every change to the framework surface bumps it, so a bump the path map above
didn't explain means the map missed something: read that diff by hand and, if a
page really is stale, extend the table in the same PR.

### What the run must not do

- Don't rewrite a page wholesale for a small change; docs churn hides real
  drift in review.
- Don't invent API shapes to fill a gap. If the source is ambiguous, say so in
  the PR body and leave the page alone.
- Don't touch `assets/style.css` or the rendering half of `assets/docs.js` —
  only `NAV`, and only when a page is added, renamed, or reordered.
- Don't merge its own PR, and don't advance the watermark outside one.

## Content provenance

Built 2026-08-07 from a fact-checked field guide (reviewed against APP-CODER-AGENTS.md,
API-CHEATSHEET.md, the contract JSON schema, and the skills). Known
simplifications are marked inline; the AppContract JSON example on
agent-environment.html is abridged but uses real schema keys from
`framework/contract/app-contract.schema.json`.
