---
name: cross-service-breaking-changes
description: Change the HTTP contract every app serves (contracts/openapi/, a Tapir contract endpoint or its DTOs) without breaking a supervisor that reads apps on older framework versions. Use before adding, removing, renaming, or retyping a field, variant, enum value, status, or endpoint; when check-contract-compatibility.sh fails; when adding a new contract document; or when changing the framework floor.
---

# Cross-service breaking changes

A supervisor calls endpoints that every app serves, and each app stays pinned to
the release it was built with. The platform must upgrade its supervisor to a
release before it runs apps built with that release. Every contract change must
therefore keep a supervisor on this release able to read apps on older ones.
Breaking changes are rare and deliberate.

Effect-trace files are the exception. Their lines stay on disk, so a supervisor
that goes back to an older release can still meet lines a newer app wrote: keep
them readable in both directions (`EffectTraceRecord`).

## Principles

- **Postel's law.** A provider is strict in what it sends: exactly the
  documented shape. A reader is tolerant in what it accepts.
- **Tolerant Reader.** Read only what you use, ignore unknown fields, and handle
  every documented variant and status, including the 404 an older app returns
  for an endpoint it lacks.

## What the check compares

`tools/contract-compatibility/directions.txt` maps each document in
`contracts/openapi/` to the directions the check compares, one row per
direction; each direction reads its severities from `<direction>.levels` beside
it. A document without a row fails the check. The check takes the rows and
severities from the merge base, so a PR's change to them applies once it merges.

`framework-app-served` has the `inverted-app-served` row, because the provider
can be older. It compares PR → merge base: this PR's reader meets an older app.
Its change messages read backwards: "removed" means this PR added it.

For a new document, choose the rows from who can run an older version:
`inverted` when the provider can, `forward` (merge base → PR) when the reader
can, both when either can.

## Safe and breaking changes

| Change to an app-served endpoint | Result |
|---|---|
| Add a response field (always required, `Option` included) | breaks: older apps omit it |
| Remove a response field | safe |
| Add a variant or enum value to a response | safe |
| Remove a variant or enum value | breaks |
| Add a success status | safe |
| Add an endpoint | safe; an older app answers 404 |
| Remove an endpoint | safe |
| Add a required request field | safe |
| Add an optional request field (`Option`) | safe unless older apps reject unknown fields |
| Stop sending a request field older apps require | breaks |

A new response field has no compatible sequence, since every response field is
documented required. Bring it to the user.

## The framework floor

The floor is the oldest framework release a platform runs and whose app
responses HEAD must read. A platform that copies this repository keeps the
release number in its own source and refuses to start an app below it; a dev
build is never refused. The numbering restarted at 0.0.1, so 118.2.x and earlier,
and the unpublished 0.1.0 to 0.3.0, are older than it.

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

1. Read each `error` line and its direction against the table above.
2. If the break is accidental, it is yours to fix.
3. If the break is deliberate, stop and bring it to the user in the PR: the
   older apps it breaks and the floor raise it needs. It merges only after the
   user approves that break in the PR.
