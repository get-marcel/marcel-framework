---
name: principles
description: "Engineering principles index: maps each situation to the principle that governs it. Use when starting nontrivial coding, design, refactoring, migration, debugging, testing, or measurement work, and before declaring a task done."
---

# Principles

Each entry names a situation and the principle that governs it. Entry `<name>` lives at `../principle-<name>/SKILL.md`, relative to this file.

## Steps

1. Match the task against every entry in the index. Read the leaf of each match in full before the first edit or design decision. Done when every matching leaf is read.
2. Re-match when the work changes situation: a bug appears, a test gets written, a number gets measured, a second fix fails, the task nears done. Read each newly matching leaf before acting.
3. In the final reply, name each principle that changed a decision and the decision it changed, one clause each. Cite only leaves read this session.

The user's instructions, memory, and the repo's `AGENTS.md`/`CLAUDE.md` override any principle they conflict with.

## Index

**Core**

- `laziness-protocol` — refactoring, sizing a diff, or tempted to add abstractions, layers, or signal threading. Bias to deletion and the smallest change.
- `foundational-thinking` — before writing logic: core types and data structures, scaffold-vs-feature order, what concurrent actors share.
- `redesign-from-first-principles` — integrating a new requirement into an existing design. Redesign as if it had been there from day one.
- `attack-the-premise` — two or more fixes sharing one premise failed the same gate. Question the premise before writing the next fix.
- `subtract-before-you-add` — sequencing an addition, refactor, or rewrite. Remove dead weight first, then build on the simpler base.
- `minimize-reader-load` — reviewing or shaping hard-to-trace code. Collapse one-caller wrappers, cut layers and hidden state, shrink mutable scope.
- `outcome-oriented-execution` — planned rewrites and migrations with phase boundaries. Converge on the target; skip throwaway compatibility states.
- `experience-first` — product, UX, or feature-scope tradeoffs. User delight over implementation convenience.
- `exhaust-the-design-space` — a novel interaction or architectural decision with no precedent in the codebase. Prototype 2–3 options and compare.
- `build-the-lever` — any nontrivial edit, migration, analysis, or check. Build the codemod, script, or generator that does or proves it.

**Architecture**

- `model-the-domain` — stateful logic, heavy branching, or a shape assumption repeated across files. Encode it in a structure: state machine, typed model, registry, reducer.
- `boundary-discipline` — wiring validation, error handling, or framework adapters. Guards at boundaries, trusted internal types, pure business logic.
- `type-system-discipline` — designing types or signatures. Illegal states unrepresentable, branded primitives, parse at boundaries, exhaustive variants.
- `make-operations-idempotent` — commands, lifecycle steps, or loops that run amid crashes and retries. Converge to the same end state.
- `migrate-callers-then-delete-legacy-apis` — a new internal API while old callers exist. Migrate and delete in one wave.
- `separate-before-serializing-shared-state` — concurrent actors might write the same file, branch, key, or object. Eliminate the sharing first.

**Verification**

- `prove-it-works` — finishing a task, before declaring done. Verify against the real artifact, not a proxy or "it compiles".
- `fix-root-causes` — debugging. Reproduce first, trace each symptom to its cause, fix it there.
- `sequence-verifiable-units` — multi-step work, and how commits and PRs stack. Small units, each ending in a check.
- `test-behavior-not-implementation` — writing, changing, or keeping a test. Call the code as its users do; assert exact results.
- `explain-the-number` — before trusting, reporting, or acting on a measured number. Find what limits it; rule out measuring the wrong thing.

**Delegation**

- `guard-the-context-window` — large outputs, long files, repeated reads, fan-out planning. Route bulk to subagents; keep summaries.
- `never-block-on-the-human` — tempted to ask "should I do X?" on reversible work. Proceed, present the result, let the human correct.

**Meta**

- `encode-lessons-in-structure` — writing the same instruction a second time, or a recurring correction. Encode it as a lint, flag, check, or script.
