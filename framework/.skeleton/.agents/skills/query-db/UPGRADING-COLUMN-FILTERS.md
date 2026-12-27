# Filters over columns in framework 0.3.0

In `where`, `count(filter)`, `firstOrReject(code, reason)(filter)` and
`ReadPredicate.where(filter)`, the parameter of the lambda is no longer a row.
It is the entity's columns, and the lambda runs once to build a query condition,
not once for every row. Most filters stay as they are. The compiler reports most
of the others, and "What a filter can say" in the `query-db` skill says what to
write instead. Three forms still compile and need a search.

Done when no filter has one of the forms below, and the app compiles and its
tests pass.

1. **A field used as text.** `row.title == s"${row.code}!"`, or `+` with a field
   of the row, throws when the filter is written. Move the whole test to
   `db.<entity>.all.filter(...)`; in a read rule, to
   `ReadPredicate.auth((row, _) => ...)`.
2. **A field looked up in a collection** in the test of an `if` or beside `==`,
   with `contains` or `indexOf`. It throws when the filter is written, except
   for a field first bound to a name, as in
   `row.note.exists(note => if notes.contains(note) then ...)`, which never
   matches. Write `if ids.contains(row.id) then a else b` as
   `(row.id.in(ids) && a) || (!row.id.in(ids) && b)`.
3. **A value that changes between rows or commits,** such as `Instant.now()` or
   a mutable variable. In `where`, `count` and `firstOrReject` it is read once
   for each call. In `ReadPredicate.where` it is read once, when the rule is
   built. A read rule must not read the clock: follow
   `UPGRADING-TIMED-READ-RULES.md` beside the `permissions-read-policy` skill.

Report each filter you changed.
