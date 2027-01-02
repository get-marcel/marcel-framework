# Migrations and absent optional fields after framework 0.0.1

This migration ships in framework 0.0.2.

`run` now gets every row that decodes in the form the framework stores it, in a spec
as at boot:

- an optional field without a value is there as `null`, where before it could be
  missing. Both decode to `None`, so code that reads entities needs no change;
- a field that the case class does not declare is gone;
- a value is in its stored form, such as `"09:00:00"` for a `LocalTime` that the row
  holds as `"09:00"`.

A row that does not decode reaches `run` unchanged. Code that reads `RawDb` still
compiles and can answer differently.

The steps below change a migration that has already shipped. They are the exception to
the rule against that: data that it already migrated never goes through it again, and a
spec or a new copy of the app needs it to answer as before. Keep its name and its
`schemaEvolutions`, and do not add a new migration for this: the framework
counts the evolutions to know which ones a stored row still needs.

1. **In `run` and its helpers,** replace a check that a raw field is there, such
   as `row.contains("dueAt")`, with a check that it has a value:
   `row.get("dueAt").exists(!_.isNull)`.
2. **Where `run` reads a field the case class no longer declares,** declare the field
   again, as an `Option`. The `custom` step that the skill suggests is for a migration
   that has not shipped yet.
3. **Where `run` compares a raw value with a literal,** compare the decoded value, or
   write the literal in its stored form.
4. **In a spec that compares raw rows before and after,** where the rows now differ
   only by `null` fields, leave those out on both sides:

   <!-- compile-check-skip: a sketch over the app's own Task entity -->
   ```scala
   def storedTasks(rows: RawDb) =
     rows(EntityName("task")).map((ref, row) => ref -> row.filterNot((_, value) => value.isNull))
   assertEquals(storedTasks(after), storedTasks(before))
   ```

   Do not compare decoded rows instead: a row that does not decode would be left out of
   both sides. A difference that none of the three effects above explains is a real one:
   the migration changed the row.

Done when no `run` takes a `null` field for a value or reads a field that is gone, every
migration spec passes, and none was removed or skipped.
