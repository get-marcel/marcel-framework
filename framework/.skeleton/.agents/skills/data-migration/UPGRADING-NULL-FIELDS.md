# Migrations and absent optional fields after framework 0.0.1

This migration ships in the first framework release after 0.0.1.

`run` now reaches every row with all its declared fields, in a spec as at boot:
an optional field without a value is there as `null`, where before it could be
missing. Both decode to `None`, so code that reads entities needs no change. Code
that reads `RawDb` still compiles and can answer differently.

1. **In `run` and its helpers,** replace a check that a raw field is there, such
   as `row.contains("dueAt")`, with a check that it has a value:
   `row.get("dueAt").exists(!_.isNull)`.
2. **In a spec that compares raw rows before and after,** where the rows now differ
   only by `null` fields, compare decoded rows:

   <!-- compile-check-skip: a sketch over the app's own Task entity -->
   ```scala
   def tasks(rows: RawDb) = TypedDb.detached[Schema](rows).tasks.all
   assertEquals(tasks(after), tasks(before))
   ```

   Any other difference is a real one: the migration changed the row.

`schemaEvolutions` need no change.

Done when no `run` takes a `null` field for a value, every migration spec passes, and
none was removed or skipped.
