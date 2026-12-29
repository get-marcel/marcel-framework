---
name: "unique-keys"
description: "Use when an entity field (or combination of fields) must be unique across the app — e.g. 'email must be unique', 'no two projects with the same name in a workspace', 'don't allow duplicate slugs'. Covers the `@uniqueKeys` / `@uniqueKeysNormalized` annotations (single-field, composite, case-insensitive), runtime semantics (OperationError.Conflict, null handling, self-exclusion on update, boot-time check), and why handlers must NOT catch uniqueness errors."
---

# unique-keys — Declarative uniqueness via `@uniqueKeys`

Declare uniqueness directly on the entity, not via ad-hoc handler checks.
Use one `@uniqueKeys` annotation per constraint; repeat for multiple.
Single-field is `@uniqueKeys("email")`; composite is
`@uniqueKeys("workspaceId", "name")`.

For human-typed identifiers where casing variants mean the same value
(emails, usernames, slugs, tag names), use `@uniqueKeysNormalized`
instead: string values are trimmed + lowercased before comparison, so
`"Bob "` collides with `"bob"`. Prefer it for any username, slug or tag
key — `@uniqueKeys("username")` would treat the two as distinct. The
stored value keeps its original casing; only the uniqueness check
normalizes. Both compare the value that the app reads, so an `Email`,
which is trimmed and lowercased when it is read, needs no
`@uniqueKeysNormalized`.

<!-- compile-check -->
```scala
@uniqueKeysNormalized("username")
@uniqueKeys("workspaceId", "name")
case class Member(
    id: RefTo[Member],
    createdAt: Instant,
    updatedAt: Instant,
    username: String,
    workspaceId: RefTo[Workspace],
    name: String
) extends Entity[Member] derives MarcelCodec, MarcelEntity:
  // Forward accessor required for every RefTo field (see create-entity).
  def workspace(using db: Db): Option[Workspace] = workspaceId.resolve
```

## Semantics

- Enforced by the framework after structural validation, before append.
  A violation is an `OperationError.Conflict` (code `UNIQUENESS_VIOLATION`)
  persisted as a `CommandRejected` event — same path as a handler-returned
  rejection.
- Postgres-default null handling: rows where any field of the key is
  missing or null are skipped from the check.
- Self-exclusion on update: re-setting a unique field to its current value
  on the same entity is fine.
- Boot-time check: if existing data violates a newly-declared constraint,
  the app fails to load. Fix the data or remove the constraint.

## Don't catch the rejection in the handler

The whole point of declaring the constraint is that the handler doesn't
carry the check. If you need generate-and-test (e.g., pick a unique slug
from a title), read `db` up front and choose a free value before
emitting the `EventDraft` — never react to a framework-thrown rejection.

Field names in `@uniqueKeys` must exist on the case class — typos fail
at compile time.
