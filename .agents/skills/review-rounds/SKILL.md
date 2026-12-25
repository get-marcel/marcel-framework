---
name: review-rounds
description: "Review pull requests in rounds: each round spawns two fresh subagents per PR, one running `code-review` and one running `quality-code-review`, posts their findings as inline GitHub comments, and has a third subagent fix or answer every comment inline; in-scope P0/P1 corrections trigger another round, up to three rounds. Use when the user asks for review rounds, a review loop, or to review PRs until clean."
---

# Review Rounds

A **round** is one pass over one PR's current head: two fresh reviewers, their findings posted as inline PR comments, and a fresh **resolver** subagent that fixes or answers every unresolved comment. Rounds repeat per PR until a round comes back **clean** (the resolver made no P0 or P1 correction that belongs in the current PR) or the PR has run **three rounds**.

GitHub is the record. Every finding lives as an inline review comment on the PR, and every response is an inline reply in that comment's thread.

Agents may post through the user's own GitHub login. Every finding, reply, and review body therefore carries the marker `Round <n> · <role>` in its first line. A comment with that marker is never human input.

## Environment

Every skill named here lives in this repository under
`.agents/skills/<name>/SKILL.md`. Read that file and follow it. Do not invoke
`code-review` by name: in Claude Code that name can load the built-in
`/code-review` or a personal copy. Give each subagent the absolute paths of the
skill files, taken from a checkout that holds them; an older PR branch may not.

The `gh` commands below state the required GitHub operation. Where `gh` is
missing or not signed in, perform the same operation with the session's GitHub
tools. Findings still go in one review on the reviewed head SHA, and every
answer still goes in its comment's thread.

## Model and reasoning effort

Explicitly set the model and reasoning effort when launching each reviewer,
any Standards or Spec subagent it launches, and the resolver. This applies
to native subagents and CLI processes.

| Environment | Model | Effort |
| --- | --- | --- |
| Claude Code | `claude-opus-5-6` | `high` |
| Codex | `gpt-6.2-sol` | `high` |

Use the row of the harness running this skill. In Claude Code, set the Agent
tool's `model` to `opus` and `effort` to `high`; the `opus` alias satisfies the
row even when it resolves to a newer Opus.

For a CLI launch, add the matching options to the existing command:

- Claude Code: `--model claude-opus-5-6 --effort high`
- Codex: `--model gpt-6.2-sol -c 'model_reasoning_effort="high"'`

Require these settings for retries too. If the required settings are
unavailable, the role is blocked: stop that PR's loop and tell the user the
review is incomplete.

## Severity

Both reviewers rank every finding on this scale; P0 and P1 are **blocking**.

- **P0 — Critical:** data loss, security exposure, irreversible corruption, or broadly broken behavior.
- **P1 — High:** likely correctness failure or a design flaw that makes the changed behavior unsafe to evolve.
- **P2 — Medium:** concrete modeling, module-depth, clarity, or maintainability problem with a bounded repair.
- **P3 — Low:** worthwhile local improvement with modest impact.

## Comment rule

The **comment rule** is the repository's own comment guideline, taken verbatim from its `AGENTS.md` or `CLAUDE.md`. Paste it into every reviewer and resolver brief. Every comment the PR adds or changes, docstrings included, falls under it; a comment that restates the code, narrates history, explains the change, or inventories the implementation breaks it.

- **Reviewers** read every added or changed comment in the diff against the comment rule and report one P2 finding listing every violating comment by file and line, with the rewrite or deletion each needs.
- **Resolvers** write every new comment to the comment rule, and before each push sweep every comment in `git diff <base>...HEAD`, rewriting or deleting each one that breaks it. The sweep is done when every comment in the diff satisfies the comment rule.

## 1. Pin the PRs

Load and run the `principles` skill first.

Take the PRs the user named. With none named, take the PR for the current branch (`gh pr view`). With no PR found, ask.

For each PR record its number, owner/repo, head branch, base branch, and head SHA.

Build an **original scope record** before reviewing code. The user's original request and linked issue are authoritative. Read the PR's opening description, first commit, and base behavior as evidence to audit against that authority. Use `gh` and git history rather than a browser. Separate:

- the requested outcome and acceptance bounds;
- behavior the PR must change to deliver that outcome;
- behavior that existed at the base and should remain unchanged;
- implementation added at any point that is not required by the requested outcome.

Treat the opening description, every commit, review comments, and edits to the PR title or body as evidence about the implementation, not as authority to enlarge the scope. If the original request is unavailable or ambiguous, ask the human rather than infer scope from a broader PR description. A human comment can change scope only when it says so explicitly. Ask the human when that intent is ambiguous.

Done when every PR resolves to a non-empty diff and has an original scope record supported by links or commit SHAs.

## 2. Review

For every PR still in the loop, spawn **two fresh subagents in parallel**, and run all PRs' rounds in parallel. A fresh subagent is newly spawned for this round: never resume or message a subagent from an earlier round, and never pass a reviewer earlier rounds' findings. Independence is what makes a clean round mean something.

Reviewers are read-only: they return a report and post nothing. Give each a self-contained brief:

- The PR number, base branch, and head SHA to review (`git diff <base>...<head-sha>`), and the working directory or worktree holding that head.
- The original scope record. Include the current PR title and description as implementation context, not as the source of scope.
- The Severity scale above, pasted in full.
- The comment rule, pasted verbatim, with the reviewer duty from the Comment rule section.
- The required model and effort, to set on any subagent the reviewer launches.
- The instruction to load and run the `principles` skill, by absolute path, before reviewing, judge the diff against every matching principle, and name the principle a finding violates.
- The instruction: inspect every changed behavior and every finding against the original scope. Return findings only, each tagged P0–P3 with file, a line present in the PR diff, evidence, consequence, fix direction, and one scope classification:
  - **Scope drift:** the PR added behavior outside the original scope. Remove or split that behavior, including defects caused by the out-of-scope code; do not deepen the expansion to make it safe.
  - **PR regression:** the PR caused or worsened a failure in behavior that belongs to the original scope. Repair it in this PR, or remove the offending PR change.
  - **Pre-existing:** the problem is present at the base and the PR does not make it worse. Record it for separate work.
  - **Broader architecture:** an independent problem that the PR did not cause or worsen, whose repair changes policy, schema, lifecycle, or architecture beyond what the original outcome requires. Record it for separate work.

Classify by scope before causality. First decide whether the changed behavior belongs to the original scope. If it does not, classify it and its defects as scope drift. For in-scope behavior, a failure the PR caused or worsened is a PR regression even when the repair is large or architectural. Only independent base problems qualify as pre-existing or broader architecture. Severity measures impact. It does not decide whether a repair belongs in this PR.

Then the lens:

- **Code Review subagent:** read and follow the `code-review` skill file, by absolute path, with `<base>` as the fixed point and the original scope record as the spec. If it cannot spawn its own subagents, it runs the Standards and Spec axes itself, one after the other.
- **Quality Code Review subagent:** read and follow the `quality-code-review` skill file, by absolute path, scoped to the PR.

Done when both reviewers of every PR have returned a severity-tagged report.

## 3. Post findings inline

Merge duplicates across the two reports into one finding. Post every finding as an inline comment in a single PR review against the reviewed head SHA:

`gh api repos/<owner>/<repo>/pulls/<n>/reviews` with `commit_id`, `event: COMMENT`, and one `comments[]` entry (`path`, `line`, `side: RIGHT`, `body`) per finding.

Each body opens with `[P1] Round 2 · Quality Code Review · PR regression` (severity, round, lens, scope classification), then the evidence, consequence, and fix direction. Anchor a finding whose line is outside the diff to the most closely related diff line, and name its real file and line in the body.

Done when every finding from both reports has a posted comment, and you hold each comment's id and severity.

## 4. Resolve

Before the third round's resolver, check for a blocking finding that was fixed in both earlier rounds and is back. If there is one, stop that PR's loop and bring it to the user with the comment links.

Spawn a **fresh resolver subagent** per PR. Its brief: the PR, its worktree and branch, the original scope record, the posted comments with ids, severities, and scope classifications, the Severity scale, and this contract:

- Load and run the `principles` skill, by absolute path, before the first edit.
- Tackle every unresolved review comment on the PR, including those from other reviewers and humans; a round's own comments come first. A comment is unresolved when its thread has no resolver reply, or when a human wrote in it after the last one.
- Recheck each finding against the base behavior and original scope before changing code. Classify comments from other reviewers and humans with the same four scope classifications.
- Decide scope membership before causality. For scope drift, restore the original boundary by removing the added behavior or splitting it into separate work, including any defects caused by that code. Do not add migrations, persistence, retries, lifecycle states, or other architecture to preserve an out-of-scope expansion. For in-scope behavior, fix a PR regression in this PR or remove the offending PR change. Repair size does not turn an in-scope PR regression into broader architecture.
- Decline a false finding. Record a pre-existing or broader architectural problem as a follow-up with a proposed issue or PR title, evidence, impact, and suggested boundary. Create the issue only when the user authorized issue creation.
- Severity does not override scope. A P0 or P1 scope drift can require removal. An independent P0 or P1 pre-existing or broader problem can require urgent follow-up. A PR regression cannot be recorded instead of corrected.
- Human comments take precedence. Apply an explicit human scope change. When a human's intent or requested boundary is ambiguous, leave the comment for the user and report it rather than guess.
- Run the comment-rule sweep over the whole PR diff (the comment rule, pasted verbatim, travels in this brief).
- Run the repo's focused checks for the touched code, commit, and push to the PR branch.
- Reply inline in every unresolved comment's thread (`gh api repos/<owner>/<repo>/pulls/<n>/comments/<comment-id>/replies -f body=...`), opening with `Round <n> · Resolver`: the scope classification and fixing commit SHA, the removed or split scope drift, the reason for declining, or the recorded follow-up.
- Return per comment id: scope classification; fixed, removed, split, declined, or recorded for follow-up; the reason; the new head SHA; and any comment left for the user.

Done when no comment on the PR is unresolved, except those listed as left for the user.

## 5. Next round or finish

- **Clean PR** (the resolver made no P0 or P1 correction that belongs in the current PR): it leaves the loop. Recorded follow-ups do not keep the PR in the loop.
- **Changed PR** (the resolver fixed a P0/P1 PR regression or removed or split P0/P1 scope drift): it re-enters step 2 at the new head SHA with fresh reviewers, unless it has run three rounds.
- **Third round done**: the PR leaves the loop after its third resolver, clean or not.

Whenever a PR leaves the loop, in any round and for any reason, list its **open blockers**: every P0/P1 finding from any round that was not fixed or removed (declined, recorded as a follow-up, left for the user, or not yet handled), plus every P0/P1 fix or removal that no later round's reviewers checked. List each with its comment link, scope classification, and status, or say that none remain.

Tell the user after each round: per PR, the blocking findings, each scope classification, what was fixed or removed, the follow-ups recorded, what was declined and why, and the comments left for them.

## 6. Report

Per PR: the original scope record, the number of rounds, every blocking finding with its scope classification, outcome, and comment link, every follow-up record, the comments left for the user, and the open blockers from step 5 (or that none remain).
