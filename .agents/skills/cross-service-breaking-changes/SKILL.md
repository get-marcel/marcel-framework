---
name: cross-service-breaking-changes
description: Change a cross-service HTTP contract (anything under contracts/openapi/, a Tapir contract endpoint or its DTOs, a response another service parses) without breaking a peer that runs an older version. Use before adding, removing, renaming, or retyping a field, variant, enum value, status, or endpoint; when check-contract-compatibility.sh fails; when adding a new contract document; or when changing the framework floor.
---

# Cross-service breaking changes

Services in Marcel never run the same version everywhere: a deploy restarts
them one at a time, Studio drains old turns, Ateliers keep old images, and
apps stay pinned to old framework versions. Every contract change must keep
working for the older side of each edge. Breaking changes are rare and
deliberate.

## Principles

- **Postel's law.** A provider is strict in what it sends: exactly the
  documented shape. A reader is tolerant in what it accepts.
- **Tolerant Reader.** Read only what you use, ignore unknown fields (the
  generated Zod objects strip them), and handle every documented variant and
  status, including the 404 an older app returns for an endpoint it lacks.
- **Expand, then contract.** Every breaking change becomes a sequence of
  PRs, each deployed before the next merges.

## Who can be older on each edge

`tools/contract-compatibility/directions.txt` maps each document in
`contracts/openapi/` to the directions the check compares, one row per
direction; each direction reads its severities from
`<direction>.levels` beside it. A document without a row fails the check.
The check takes the rows and severities from the merge base, so a PR's
change to them applies once it merges. Choose the rows from who can run an
older version:

| Edge | Older side | Rows |
|---|---|---|
| Studio and Atelier → controller `/admin/...` (`controller-admin`) | Readers. Deploy restarts the controller before a new Studio starts and rejects backward deploys; an old Studio can drain running turns against the new controller for up to 10 minutes; a running Atelier keeps its image until it is recycled. | `forward` |
| Controller, router, Studio → app-served framework endpoints | Providers. Apps stay pinned to their framework version; readers always run HEAD. | `inverted-app-served` |
| Router ↔ controller internal protocol (`router-internal`, `controller-internal`) | Either. They call each other; the router restarts after the controller, and only when its scope or protocol changed. | `inverted` and `forward` |

- **Forward** compares merge base → PR: an older reader meets this PR's
  provider.
- **Inverted** compares PR → merge base: this PR's reader meets an older
  provider. Its change messages read backwards: "removed" means this PR
  added it. `inverted-app-served` also passes an added endpoint.

## Safe and breaking changes

| Change | Forward (older reader) | Inverted (older provider) |
|---|---|---|
| Add a response field (always required, `Option` included) | safe | breaks: older providers omit it |
| Remove a response field | breaks | safe |
| Add a variant or enum value to a response | breaks | safe |
| Remove a variant or enum value | safe | breaks |
| Add a success status | breaks | safe (demoted) |
| Add an endpoint | safe | safe on app-served endpoints only; breaks on the internal protocol |
| Remove an endpoint | safe once deprecated in an earlier PR; breaks otherwise | safe |
| Add a required request field | breaks | safe |
| Add an optional request field (`Option`) | safe | safe unless the older provider rejects unknown fields |
| Stop sending a request field the older provider requires | safe | breaks |

The `Option`-as-`null` and `kind` encodings are in
`app-supervision/CONTRACT-ENDPOINTS.md` under Wire rules.

## Recipes

Update the reader first, deploy, then change the provider. A step marked
**red** fails the check: it merges only after the user approves that break
in the PR.

- **New response variant, enum value, or success status on a forward edge.**
  Studio's Zod is generated from the document, so a reader can handle the
  value only once the provider's type declares it. PR 1 (**red**): declare
  it in the provider's type and handle it in every reader (Studio's
  exhaustive `switch` on `kind` fails `tsc` until it does); the provider does
  not send it yet. PR 2, after PR 1 is deployed and old readers have
  drained: the provider sends it. The document does not change, so PR 2 is
  green.
- **New response field on a forward edge.** Add it; an `Option` field reads
  `T | null`.
- **Rename or retype a field on a forward edge.** PR 1: add the new field
  beside the old one and move every reader to it. PR 2 (**red**), after PR 1
  is deployed and old readers have drained: stop sending the old field.
- **Remove an endpoint.** PR 1: mark it deprecated (Tapir `.deprecated()`)
  and move every reader off it. PR 2, after PR 1 is deployed and old readers
  have drained: remove it. Removing a deprecated endpoint is green.

These have no compatible sequence under the current rules; bring them to the
user:

- **New response field on an inverted edge.** Every response field is
  documented required, `Option` included, so the check fails.
- **New endpoint on the internal protocol.** Its inverted row fails in every
  PR order: an older provider lacks the endpoint.

## The framework floor

The floor is the oldest framework release a platform runs and whose app
responses HEAD must read. A platform that copies this repository keeps the
release number in its own source and refuses to start an app below it; a dev
build is never refused.

`contracts/floor/framework-app-served.json` records the floor: its release in
`frameworkVersion`, and one payload per response variant and status of every
`framework-app-served` endpoint, captured from that release's own routes and
encoders. A bodiless status has a null body. Only a floor raise changes the
file; generation never writes it.

A deliberate framework break fails the floor tests, so it raises the floor in
the same PR. To raise the floor:

1. Confirm in production which live apps fall below the new floor and that the
   user accepts they stop starting.
2. In one PR here, set `frameworkVersion` to the new floor release, replace the
   payloads with what that release prints, make required the optional fields
   introduced at or below it, and delete the code for shapes no app at or
   above it can send.
3. After it merges, the platform syncs its copy and, in the same PR, raises its
   release number to `frameworkVersion` and deletes its own code for those
   shapes.

## Run the check

```bash
./check-contract-compatibility.sh                  # merge base with origin/main
./check-contract-compatibility.sh origin/<branch>  # stacked PR
bash tools/contract-compatibility/test.sh          # after changing the check
```

It caches the pinned, checksum-verified oasdiff, compares the working tree's
documents with the merge base, and prints every change with its direction. Run
`./generate-contracts.sh` first so the documents are current. CI runs on the
PR's merge commit, so it compares what merging would change on the base
branch; a stacked PR is checked against its parent until it is retargeted.

## When the check fails

A red contract check blocks merging.

1. Read each `error` line and its direction against the tables above.
2. If the break is accidental, it is yours to fix: rework the change into a
   recipe sequence, with the reader updated first.
3. If the break is deliberate (a **red** recipe step, or no recipe fits),
   stop and bring it to the user in the PR: the edge, the older peers it
   breaks, and the expand/contract plan. It merges only after the user
   approves that break in the PR.
