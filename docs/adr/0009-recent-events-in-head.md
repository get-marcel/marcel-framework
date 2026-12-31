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
Each following line is one event, encoded as in a segment. The segments hold the
log up to those events, `segmentsEnd` in the code.

HEAD holds at most 32 events and 16 KB (`HeadCapacity`). A commit that would pass
either stores one segment with the events of HEAD and its own, then replaces HEAD
with one that covers the segment and holds no events. So one commit in about 30
takes two requests, as all did before, and so does a large one.

## Why

On December 31, 2026, from a Fly Machine to a single-region Tigris bucket in the
same region, a prototype took the median commit from between 102 and 109 ms to
between 64 and 78 ms.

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

**The limits bound what a commit uploads**, since each one sends HEAD whole. They
start low on purpose: higher ones save requests and send more bytes.

**Segments numbered in order, without HEAD, were rejected.** The name of the next
segment would be the fence. But a merge deletes segments and frees their names, so
a writer that was replaced long ago could store one and take it for a commit.

## Consequences

- S3 has the recent events only in HEAD. Losing or rewriting that object loses up
  to 32 confirmed events, where before it lost only the position.
- A single commit without an answer from S3 may have been stored, so it ends as
  unknown where a failed segment PUT ended as not committed. The writer stops in
  both cases, and the next boot reads what S3 has.
- The first writer of this version rewrites an old HEAD in the new format when it
  claims it. Segments do not change. An older release still reads that HEAD, so a
  deploy that fails before its first commit gives the app back. It refuses to start
  on a HEAD with events, so after a commit there is no way back to it.
- The bucket must give conditional writes and reads one order for every machine
  that can write. A Tigris bucket with the Global location does not across
  regions, neither with this design nor with the one before.
