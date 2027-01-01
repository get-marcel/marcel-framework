---
status: accepted
---

# S3 segments are gzipped JSON lines

A segment of an app's S3 log held its events as plain JSON, one per line. It now
holds the same lines gzipped, under a key that ends in `.ndjson.gz`. HEAD already
deflated its recent events (see [ADR 0010](0010-recent-events-in-head.md)).

Recorded for FEL-785.

## Why

Events repeat their field names and share ids. On January 1, 2027, with generated
events of a task app, a segment of 1,000 events took 465 bytes per event plain and
100 gzipped.

**JSON, not a binary encoding.** Inside a compressed segment, field names cost
little, so CBOR saved few bytes. With JSON, `gunzip` and a text viewer are enough
to read the canonical copy of an app's data, with no Marcel release at hand.

**gzip, not zstd.** The JDK has gzip. A zstd library adds a 7 MB native binary to
every app.

## Old logs and old releases

Segments are write-once, so those an app already has stay plain. A reader takes
the encoding from the extension of the key, and a log can mix both.

Release 0.0.1 lists only `.ndjson` keys. Over a log with gzipped segments it would
see a shorter log, lower HEAD to it, and write over confirmed events. It also
ignores the `format` in HEAD. So HEAD says which encoding its segments may have:

| Segments may be | `format` | The seq where the log ends |
| --- | --- | --- |
| Plain | none, or 2 | `lastSeq` |
| Gzipped | 3 | `logEnd` |

Release 0.0.1 needs `lastSeq`, so it refuses to start on format 3.

- The commit that stores a segment moves HEAD to format 3. Claiming HEAD does not,
  so a deploy that fails before its first commit gives the app back.
- A merge writes the encoding that HEAD names when it starts. While HEAD is still
  in format 2, merges stay plain.
- A new log starts in format 3.

## Consequences

- Once an app stores a gzipped segment, release 0.0.1 cannot take it back. It can
  never read a log that this release created.
- A merge reads and compresses its segments again, where it used to join their
  bytes. That takes more CPU, in the background.
