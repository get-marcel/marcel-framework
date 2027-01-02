# Migrations and absent optional fields after framework 0.0.1

This migration ships in framework 0.0.2.

`run` now gets every row that decodes in the form the framework stores it, in a spec
as at boot:

- an optional field without a value is there as `null`, where before it could be
  missing. Both decode to `None`, so code that reads entities needs no change;
- a field that the case class does not declare is gone;
- a value is in its stored form, such as `"09:00:00"` for a `LocalTime` that the row
  holds as `"09:00"`;
- the framework's `_createdAt` and `_updatedAt` are there, also when the spec's raw row
  leaves them out.

A row that does not decode reaches `run` unchanged. Code that reads `RawDb` still
compiles and can answer differently.

The steps below change a migration that has already shipped. They are the exception to
the rule against that: data that it already migrated never goes through it again, and a
spec or a new copy of the app needs it to answer as before. Keep its name and its
`schemaEvolutions`, and do not add a new migration for this: the framework
counts the evolutions to know which ones a stored row still needs.

1. **In `run` and its helpers,** treat a `null` field as one without a value. Replace
   `row.contains("dueAt")` with `row.get("dueAt").exists(!_.isNull)`, and put
   `.filterNot(_.isNull)` after the `get` in a match or a default: `row.getOrElse` now
   answers `null`, not the default.
2. **Where `run` reads a field the case class no longer declares,** look for an evolution
   that removes or renames it.
   - With none, declare the field again, as an `Option` of the type its values have. A row
     with a value of another type does not decode, and the app does not start.
   - With one, do not declare it: at boot that evolution already hid the field from `run`
     before the upgrade. Take the read out of `run`, and out of its spec the seed of that
     field and the assertions about it. Keep the rest of the spec.

   The `custom` step that the skill suggests is for a migration that has not shipped yet.
3. **Where `run` compares a raw value with a literal,** compare the decoded value, or
   write the literal in its stored form.
4. **In a spec that compares raw rows before and after,** where the rows now differ
   only by `null` fields and the framework's own, leave those out on both sides:

   <!-- compile-check-skip: a sketch over the app's own Task entity -->
   ```scala
   def storedTasks(rows: RawDb) =
     rows(EntityName("task")).map((ref, row) =>
       ref -> (row -- EntityRecord.frameworkFieldNames).filterNot((_, value) => value.isNull)
     )
   assertEquals(storedTasks(after), storedTasks(before))
   ```

   Do not compare decoded rows instead: a row that does not decode would be left out of
   both sides. A difference that none of the effects above explains is a real one:
   the migration changed the row.

Done when no `run` takes a `null` field for a value or reads a field that is gone, every
migration spec passes, and none was deleted or skipped.
