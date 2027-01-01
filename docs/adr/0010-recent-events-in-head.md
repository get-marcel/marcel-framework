---
status: accepted
---

# HEAD holds the most recent events, so a small commit is one S3 request

HEAD is the one object of an app's S3 log that is replaced. It used to say only
which epoch owns the log and where it ends, so each commit took two requests, one
after the other: a segment with its events, then a HEAD that covers it. HEAD now
holds the most recent events too. A commit adds its events there with one
conditional PUT.

Recorded for FEL-786.

## The format

The first line of HEAD is `{"format":2,"epoch":…,"lastSeq":…,"recentEvents":…}`.
After it come those events, one per line as in a segment, deflated together. The
segments hold the log up to them, `segmentsEnd` in the code.

[ADR 0011](0011-compressed-segments.md) adds format 3, for logs with gzipped segments.

A commit stays in HEAD while HEAD has at most 32 events and 1,024 stored bytes
(`HeadCapacity`). The commit that would pass either stores one segment with the
events of HEAD and its own, then replaces HEAD with one that covers the segment and
holds no events. That is two requests, as every commit took before.

## Why

On December 31, 2026, an app on a Fly `shared-cpu-1x` Machine, with a single-region
Tigris bucket in the same region and one write at a time, answered its median
write in 75 to 83 ms before and 41 to 47 ms after, over six runs of each.

**The slowest writes got slower.** In the same runs, about one small commit in eight
did not fit in HEAD and still took two requests, so p95 is the time of such a commit.
It went from 93 to 109 ms before to 116 to 139 ms after: the segment also stores the
events of HEAD, which takes it over the 1 KB below.

**HEAD has to stay under 1 KB for that.** The same day, Tigris took 31 ms for a
PUT of up to 1,024 bytes and 69 ms for a larger one, whether the key was new or
not. A small segment and a small HEAD took 62 ms, so the first version, with up to
16 KB of plain JSON in HEAD, was no faster than two requests. Events repeat their
field names and share ids, so 1 KB holds about 16 small ones deflated.

**A commit over 1 KB by itself gets no exception.** In HEAD it would take one
request of 69 ms, but the next commit would then have to write it again in a
segment, for 69 and 31 ms more. Stored in a segment at once it takes 100 ms, and
the next small commit takes 31 ms.

**The commit point stays the same.** A commit exists once a PUT of HEAD, on the
condition that nobody replaced the HEAD its writer last saw, succeeds. A new writer
claims HEAD with its epoch before it reads the log, which fences the one before,
and keeps the recent events as they are.

**A segment takes the recent events along.** A writer can store a segment and never
get its HEAD through. That segment starts right after `segmentsEnd`, and the first
segment a later epoch stores starts there or before it. Readers prefer the newest
epoch among the segments that hold a seq, so they never take the lost one. A
segment with only the new events would leave the recent ones nowhere.

**No task moves events in the background.** An earlier design copied them to a
segment while commits went on. It needed a second writer of HEAD in each process,
a larger limit for the time a copy takes, and a rule for a copy that fails. Having
the commit that does not fit do the work costs that commit one more request.

**The limit of 32 events bounds what HEAD alone holds.** It starts low on purpose.

**Segments numbered in order, without HEAD, were rejected.** The name of the next
segment would be the fence. But a merge deletes segments and frees their names, so
a writer that was replaced long ago could store one and take it for a commit.

## Consequences

- S3 has the recent events only in HEAD, so deleting or rewriting that object
  destroys up to 32 confirmed events. Before, the segments still held them all.
- A writer that finds segments but no HEAD refuses to start, instead of starting an
  empty log over the old one. An app whose only events were in HEAD has no segments,
  so a lost HEAD still makes it start empty.
- A single commit without an answer from S3 may have been stored, so it ends as
  unknown where a failed segment PUT ended as not committed. The writer stops in
  both cases, and the next boot reads what S3 has.
- The first writer of this version rewrites an old HEAD in the new format when it
  claims it. Segments do not change. An older release still reads a HEAD without
  events, so a deploy that fails before its first commit gives the app back. After
  that it can take the app only while HEAD holds no events, right after a commit
  that stored a segment.
- An older release that cannot read HEAD refuses to start. One that is already
  running, after a handoff, tries to take the app back again and again, and only
  answers reads until the newer machine returns.
- The bucket must give conditional writes and reads one order for every machine
  that can write. A Tigris bucket with the Global location does not across
  regions, neither with this design nor with the one before: on December 31, 2026,
  two regions that wrote to one lost 281 of 646 confirmed writes. An app refuses to
  start on a Global or dual-region bucket, and starts when the storage does not
  answer `GetBucketLocation`.
