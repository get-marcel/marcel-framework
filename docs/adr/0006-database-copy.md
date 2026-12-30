---
status: accepted
---

# A copy of the database file in S3 is where a boot starts

The writer keeps a copy of its SQLite file in the bucket, beside the canonical
log. A machine with an empty disk downloads that file and reads only the events
after it. Before, each boot downloaded the whole log, wrote it to disk again, and
computed every table from it.

Recorded for FEL-752.

## Why

On December 28, 2026, with 1,022,000 events, a boot on an empty disk took 45.5 s
with 256 MB of heap: 16.7 s to write the log and 27.3 s to compute the tables.
From the copy it took 4.0 s. S3 was a local folder in both cases, so neither
number has network time.

**The log stays the source of truth.** The copy is a cache of the log up to one
event, its anchor. Before using it, boot checks that the canonical log has that
event at that seq. Two logs that share an event share everything before it, so
this also refuses a copy left from a log that was wiped. A copy that is missing,
altered, or written by another store format is ignored, and boot reads the log.
The store format covers the encoding of events too, since boot no longer encodes
them again.

**The copy holds the whole file, with the events.** Record history, the check for
a repeated command and the numbering of new events all read the local log.
Without it, a command sent again could run twice.

**The copy ends where the tables stand.** A commit reaches the local log first,
then S3, and only then the tables, which move together with their position. SQLite
copies the file in one read transaction while writes go on, and the events after
that position are deleted from the copy. What is left agrees with itself and was
confirmed by S3. This holds only after promotion: boot moves the tables over the
events it wrote itself, and S3 gets those at promotion. So no copy is made
before it.

**The object that names the copy is written last**, on the condition that nobody
replaced it meanwhile. Until then readers find the previous copy. The file
travels in parts of 4 MB, each with its digest, so neither side holds it in
memory. A writer that is stopping can still replace the copy that a new one is
downloading, so a download that fails looks once for a newer copy.

**The file is written and sent slowly.** On a Fly `shared-cpu-1x` Machine, whose
disk takes 16 MiB/s, a copy of 1 GB at full speed held each write of the app for
180 to 800 ms, against 70 ms without it. At 4 MiB/s, writes took their normal
time while the machine had CPU credit left, and the copy took 8 minutes instead
of 3.

**A machine that waits for the writer prepares meanwhile.** Whoever holds the
lease goes on serving while the next machine restores the copy, computes tables
for its own code and follows the log. So a release that computes every table again
costs time before the switch, not during it. That work needs no lease, since it
only reads S3. It happens in the app's own file, so a machine whose disk already
has one only reads the end of the log. Whatever stops the old process, or asks it
to release its lease, should do so after the boot log says `standby: ready`. A
machine whose preparation failed logs `standby: another process holds the lease;
waiting without preparing` instead, and `ready` never comes.

**On Fly, a machine whose preparation spent its CPU credit saves some before it is ready.**
A shared machine without credit runs at a sixteenth of its speed. Computing the
tables of a million rows can spend all of it, and the switch then took over a minute
while the previous machine refused writes. So before the next machine logs `ready`
and asks for the app, it stays almost idle until it has the CPU time of a switch,
or for about 4 minutes at most. It still follows the log, and the previous machine
serves the app. The deploy takes that much longer.

A machine cannot read its credit, but the kernel shows the time that the host
withheld from it, as stolen time. The credit counts as spent when at least 5% of the
CPU time that the preparation wanted was withheld. A total in seconds would also be
reached by a long preparation on a busy host. A machine that ends its preparation
with a little credit left does not wait, and can run out of it during the switch.

Measured on December 30, 2026, on `shared-cpu-1x` machines of 1 GB with 1,000,000
events, one run each. A new machine had about 50 s of credit. While it lasted, the
host withheld 0.45 s of 50 s from a busy loop, and afterwards over 90% of the time. In
a release that adds one field, the credit ran out after about 90 s. An idle prepared
machine then saved 6.05 s in 168 s while it followed the log. The switch, from the
free lease until the previous machine saw the next one answer, took 4 s and about
4.2 s of CPU time.

**On Fly, the prepared machine asks for the app itself.** The lease names the
address of the machine that holds it, on the app's private network. A machine that
is ready asks the holder to hand the app over, in a call signed with the app's auth
secret. One that cannot prepare logs `standby: could not prepare the database`,
tries again after a pause and does not ask, so a broken release leaves the old
machine serving. The holder first starts no more jobs and lets the running ones
finish, for at most 20 seconds, while it still writes. If one takes longer, the app
stays where it is, and the next machine asks again. The wait is that short because a
command can wait for the effect of a job. Such a command can report a timeout at a
switch, although the new machine runs the effect later. Then the holder stops
writing: new writes wait, commands that already run finish, with no limit on their
time, and the lease is given up. So one slow command can make the others wait too
long. The holder goes on answering reads. It holds each new write until the machine
that has the lease serves the app, and then answers it with `fly-replay`, so the Fly
proxy sends it to that machine. The status is 503, so that a caller that does not
pass the proxy does not take it for a done write. Nobody else gets a refusal, except
for a write that waits longer than 25 seconds, for a request body over 1 MB that
arrives after the old machine stopped writing, which the proxy cannot send again,
and for a write that arrives while the bodies of those that wait take 32 MB. A
browser gives a write up after 30 seconds, so the refusal still reaches it.

**Reads move last.** The proxy sends nothing to the new machine before its health
check passes, so a read sent there earlier would wait. The old machine answers reads
until the new one has received a request through the proxy, which it knows from the
`Fly-Forwarded-Port` header. Then open screens are disconnected and connect again
there. While that request does not come, they are disconnected once a minute, since
their new connection can be the one that reaches the new machine. Until the old
machine notices, at most a moment later, a read can lack the first write that ran on
the new one. Reads that do not come through the proxy, such as Fly's health checks,
are answered where they arrive.

A replayed request reached the new machine only after its Fly health check had
passed. On December 29, 2026, with `shared-cpu-1x` machines of 1 GB, a small app and
`fly deploy --strategy bluegreen`, three releases answered every write and read sent
during them, 6,286 in all, with no error. The slowest write took 22.8 s with a check
every 15 seconds, and 7.3 and 9.3 s with one every 2 seconds.

The machine that gave the app away watches the lease and the other machine for as
long as it lives. When the other one stops answering, the old one answers reads and
holds writes again. If the other one had already written, these reads lack what it
acknowledged, for as long as it does not answer or until the old one has booted
again. If the other machine died, its lease expires within 30 seconds. When the
lease stays free for 5 seconds, the old machine takes it back and runs the writes
that wait. It cannot do that once the other machine wrote to the log, because its
own state lacks those events, so it reads HEAD before it claims anything. It then
ends with a failure, so that the host starts it again and it boots from the log. The
end takes at most 5 seconds: after that the process is halted, whatever connections
are open. So the app writes again about 35 seconds after the other machine died, or,
if that one had written, after about 40 seconds, the restart and a boot. As with any
return to an older release, that boot fails if the log holds a migration that the
release does not know.

**A release whose home page fails gives the app back before it writes.** The next
machine can render `/` only once it has the lease, since its boot applies migrations
to the state. So it renders `/` itself, before it listens and before the first write
to the log. If the answer is an error, or takes over 10 seconds, and the previous
machine still answers, the boot fails and gives the lease up. The log has not moved,
so the previous machine takes the app back and runs the writes that wait. Without
that check, writes failed until the deploy gave up on the health check. If no
previous machine answers, the app starts anyway: a broken page is better than no app.

The machine that had the app just before does not ask for it back, or two machines
would exchange it forever. The lease remembers one machine only, so with three, the
oldest can ask again.

A new machine that dies and restarts must not win the race for its own lease each
time, or a broken release would keep the app. When a machine finds a free lease that
names itself, it asks whether the machine before it still answers. If so, it leaves
the lease free for 20 seconds: the 5 that the other one waits, the 5 in which its
process ends, and 10 for the host to start it again. If the other one needs longer,
the new machine takes the app. If the other one does not answer, it takes the lease
at once.

The lease of a release from before this handoff names no address, so nobody can ask
its machine for the app. That machine must be stopped once, after `standby: ready`.

All this needs Fly, S3 and `MARCEL_PROMOTION=at-boot`, and a `MARCEL_HOST`, if set,
that listens on IPv6. Elsewhere no machine has an address, and whoever runs the
release stops the old process.

**The disk can be a copy of the old machine's.** The copy must be a snapshot of
the whole volume at one instant. `cp` or `rsync` on the files of a running app is
not safe: the main file and its `-wal` can come from different moments, and boot
does not detect that.

**On Fly, `marcel deploy` makes that copy.** Fly has no blue-green for an app with a
volume, and `fly deploy` stops a machine to update it in place. So the script copies
the volume, creates a second machine that only sleeps, and points `fly deploy` at that
one. The machine must run beforehand: Fly can skip the start and the health check of one
that is stopped, and still reports success. For the same reason the script reads back
that the new machine runs and passes its checks before it removes anything. If Fly does
not answer, it keeps both machines, since the new one may have the app. The new
machine keeps the id of the volume that it replaced. By it, the next deploy finds a
volume that Fly refused to delete while the copy still read it, and tells the new
machine from the previous one when a deploy was interrupted. The previous machine
leaves Fly's proxy before it stops, since the proxy learns of a stop a moment late and
would still send it requests.

**On one disk, one process at a time prepares and opens the file.** With a bucket,
a process locks `app.db.lock` before it looks at the lease, and waits for the
lock if another one has it. It unlocks the file once its store is open. From then
on SQLite tells the others that the file is open. A process that finds it open
asks again every 2 seconds, since a shell or a backup can have it open for a
moment, and prepares once the file is closed. It stops asking when the lease is
free. The lock does not last until the process ends, since a process that gave its
lease to a replacement stays alive with its store open.

Each of the two waits is logged once, as `another process of this machine is
preparing or opening the database` or `another process of this machine has the
database open`. After a line with `another process of this machine`, `ready` does
not come while that process goes on. If it is the app's old process, stop it
without waiting for `ready`.

**A framework from before the lock, such as release 0.0.1, is only partly
covered.** On the same disk, it is seen only while its store is open. It is not
seen while it waits for the lease, nor while it holds the lease and has not
opened its store yet. Then both processes can use one file at the same time:
either can fail, and the file can no longer be trusted. S3 still has every write
that was acknowledged, so stop both processes, delete `app.db` with its `-wal`
and `-shm`, and then start one. A new machine with its own disk never meets this
case.

**A copy is renewed when replaying what came after it starts to cost.** That is
5,000 events and a 20th of what the copy holds. A smaller app has no copy, since
reading its log is as fast. The copy also names the code that computed its
tables, and a writer whose code computes other tables replaces it.

**A release goes on from the tables of the release before.** The stamp of the
tables says, per entity, which schema evolutions its rows went through and which
code computes its columns from a row. Most releases change neither. A new
evolution that adds or removes a field is applied to each stored row, and other
code only computes the columns again. The rows are read back from their columns
(see `0007-columns-hold-the-record.md`), and one that comes out the same is not
written. `AppCode` finds what code computes them by
following references between the app's compiled classes, so an edited page or
handler leaves the tables alone. It errs on the side of going through rows for
nothing: a class counts as a whole, and an entity with an invariant on groups
counts with all that `Invariants.exhaustive` names. A class file also names the
classes nested in it and beside it, so everything nested in one object counts
together. With an old `transformField` in an object of migrations, each migration
added to that object rebuilds the tables, and a top-level one leaves them alone.
One object can declare several sets, so the stamp also names the declaration and
has a digest of its entries. The whole app counts where the references do not
show everything: when an object takes values from around it, when the entries of
a set use a local value, and when code it reaches can read a resource or load a
class by name.

**What a stamp does not see.** Code that reads the environment, a system property
or a file outside the class path can compute other values with an equal stamp.
That was so when a stamp named the whole class path. Four cases were seen then
and are not now:

- The framework, its libraries or the JVM stores another value than before, and
  no sample shows it (see `0008-framework-rows.md`).
- An object that computes a row holds mutable state, and code that it does not
  reach sets it. Only an edit of that other code goes unseen.
- A library of `BuildFingerprint.LibraryPackages` reads a resource of the app on
  its behalf. None does when it computes a row.
- A file in a jar is replaced by one with the same name, size and CRC-32, the
  checksum that the jar holds of it.

**The log decides whenever a row might not.** A schema evolution runs on each
event of a replay. Adding or removing a field gives one result on the events and
on the finished row, and boot checks the cases where it would not. A release that
brings any other step rebuilds the tables from the log:

- `renameField` fails a replay when an event has both names with two values. The
  row that shows it may be deleted, so the finished rows cannot rule it out, and
  the release must fail instead of a rebuild long after it.
- `transformField` and `custom` run the app's code, which can depend on which
  fields one event has.

A row shows only what it has a column for, so more cases read the log:

- The log can have a value for a field that is new to the entity: an event names
  the field, an applied `addField` or `renameField` does, or the entity has an
  applied `custom` step.
- A row's column restates what the log wrote.
- A row has no value in a field that gains a default or is required. NULL stands
  for a null and for an absent field, and a decoder can read those differently:
  a `Double` reads null as `NaN`, and refuses a record without the field.
- A row does not decode any more, so the record must be as the log has it.

An old `transformField` or `custom` keeps costing. The stored rows went through
its function, so they stay only while the code that its migration reaches is the
same, and that includes the entity's own class. A later release that changes this
entity, as a new evolution of it usually does, rebuilds the tables again.

An edited evolution also rebuilds them, as do one that sorts before an applied
one, another default for a field, and a framework that stores other rows (see
`0008-framework-rows.md`). So does an event of a later version than the stored
rows went through. A release that lacks an evolution, such as a rollback, leaves
such rows, and a replay does not apply that evolution to the event again. Boot
looks for one in the log before it applies a new evolution, which takes 1.2 s for
a million events.
Applying every evolution to finished rows, in a replay too, would avoid that
rebuild, but change what old migrations of existing apps give.

Measured with 1,042,000 events, 256 MB of heap and the copy in a local folder:
3.6 s for a release that touches no entity, 12.4 s when the 714,000 rows of an
entity with an invariant are computed again, and 28.9 s for a rebuild. On
December 29, 2026, with 1,000,000 events and the same heap, a release that adds a
field to three entities, one of them with 670,600 rows, took 17.1 s. It took
24.7 s when a new field copied the table.

**A local file is used the same way.** When the disk survived, boot checks the
anchor of the file it has, and downloads nothing but the events after it. When
the copy is ahead of that file by as much as would renew a copy, boot takes the
copy instead.
