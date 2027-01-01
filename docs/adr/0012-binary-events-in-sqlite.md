---
status: accepted
---

# SQLite holds events as compressed CBOR

An app's SQLite file had one row per event, with the event as JSON text, and six
indexes over JSON paths to find the events of a record, command, job or
transaction. Now a row holds up to 32 consecutive events that were added
together, as deflated CBOR, and two small tables find the row. Events stay JSON
everywhere else: in memory, in the S3 log and in each API.

Recorded for FEL-785.

## The format

| Table | Holds |
| --- | --- |
| `event_blocks` | `last_seq`, the seq of the last event in the row, and `body`: at most 32 consecutive events that were added together |
| `event_ids` | The seq of each event id |
| `event_keys` | The rows that concern a transaction, client request, record, user or requested job, and the row with the migration record of a transaction |
| `event_names` | The names that `body` gives by number |

`body` is CBOR ([RFC 8949](https://www.rfc-editor.org/rfc/rfc8949)), deflated
without a dictionary. In it, and in the two lookup tables, a UUID takes 16 bytes
instead of 36 characters.

Reading it gives back the same JSON text, so nothing that an event says is lost,
not even the difference between `1` and `1.0`.

## Why

On January 1, 2027, in a prototype with generated events of a task app, an event
with its indexes took 712 bytes as JSON rows and 204 in this format. Measured
again with the final code, it takes 205 when the app writes it, two events per
commit, and 198 when a boot reads the log from S3. Most of the
712 were indexes: each repeats ids of 36 characters.

**CBOR, not JSON.** Compressed JSON with the same names took 209 bytes, close to
CBOR. But CBOR is read again with less CPU, which every boot without a database
copy pays: 7.5 to 9.1 µs per event against 9.7 to 10.6 for JSON rows, on a Fly
`shared-cpu-1x` Machine.

**The names are in the file.** A new name of a kind, entity, field or command gets
the next number, in the commit that first uses it, and keeps it. So an old event
reads the same after the app or the framework renames or removes something, and
no release has to carry a list. Names inside app data stay in `body`, since an app
can have any number of them. A client can send arguments with any name, and the log
keeps them, so an argument never adds a name, but uses the number of one that is
there, such as that of a field. An event that the app writes takes 223 bytes, not
205, when no argument has the name of a field.

**No blocks larger than a commit while the app runs.** Blocks of 1,000 events took 181 bytes
per event, but need a task that gathers them in the background. A conversion or a
boot from S3 adds many events at once, and there a row holds 32, whatever
their commits.

**Our own encoder.** It writes names as numbers and UUIDs as bytes while it walks
the JSON, which a CBOR library does not do, and it is one file with no dependency.

## Files that exist

The first boot of this release converts a file of the old format in one
transaction. Before it drops the old rows, it reads the new ones back and compares
every event, and its seq, with the old row. If one differs, or anything fails, the
file stays as it was and the app does not start. This matters most for an app
without S3, whose file is its only copy.

An app with S3 takes neither its old file nor its old database copy: its first boot
reads the whole log. A release before this one refuses a converted file, and with
S3 reads the log again.

## Consequences

- A SQLite tool no longer shows the events. `marcel app events` prints them as
  JSON, and in an app's image `marcel.server.EventLogPrinter` does.
- A lookup decodes each row it finds, so finding one event costs up to 32.
- The check for changed fields when an app updates decodes the log once, instead
  of asking SQLite for a JSON path.
