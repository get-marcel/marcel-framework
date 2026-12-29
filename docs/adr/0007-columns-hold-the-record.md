---
status: accepted
---

# The columns of an entity's table hold the whole record

A row of an entity's table is the record: its columns give back exactly what the
app reads. Before, each row also had the record as JSON in a `_row` column. Reads
decoded that JSON, and filters ran on the other columns.

Recorded for FEL-770.

## Why

With two versions of a record in one row, a filter can choose a row by one value
and the app then read another. One version cannot disagree with itself. It is
also smaller: with 1,000,000 events on December 29, 2026, the file went from
1,560 MB to 1,157 MB, and its entity tables from 836 MB to 434 MB with indexes.

**Each field has a form that keeps its value exactly** (`ColumnForm`): text, a
64-bit integer, a real, a flag, or a JSON document for a field of more than one
value. SQLite filters and sorts the first four by value. What a column would
change is refused: a write whose codec gives such a value is rejected, and boot
fails on a stored one, as it does on a record that does not decode. A field
without a value is NULL, whether the log says null or nothing.

**A column holds the encoded form of the decoded value**, since that is what a
filter compares with. `"09:00"` in the log is `"09:00:00"` in the column. Other
code could read the two differently, so such a row is marked (`_restated`), and
a release that changes its entity reads the log again.

**A record that does not decode has no columns to be in.** It is kept whole in
`undecoded_rows`. A migration can repair it while the app boots, and boot fails
if one is left, so a running app has none.

**A release that adds a field adds a column.** SQLite adds it, with the default,
without writing the rows. Boot still reads each row of the entity, since the code
of its other fields may have changed too, and writes only those that differ. The
log decides when it could have a value for the field that no column kept.

## Consequences

- A field that the case class no longer declares is in the log, and not in
  `db.rawDb`. A migration that needs one reads it in a `custom` step, which gets
  each event.
- Reading one row by ref takes 0.027 ms instead of 0.017 ms, as it has more
  columns to read. Filters, scans and writes take the time they took.
