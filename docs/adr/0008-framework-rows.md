---
status: accepted
---

# A framework upgrade keeps the tables while it stores the same rows

An app with a new version of the framework goes on from its entity tables when
that version stores the same rows for a fixed log of samples. Before, any change
in the code of the framework, Scala, cats, circe or the JVM made it compute every
table from the log again.

Recorded for FEL-775.

## Why

Most releases of the framework change nothing in the tables, and an app with a
million events pays about half a minute for each rebuild. A version number that
a person must raise would be forgotten one day, and the app would then keep rows
that the new code does not compute.

**The result decides, not the code.** `framework/test/resources/row-samples.ndjson` is a
log with rows of every entity of the framework and of a small app
(`SampleSchema`): every kind of field, default, event and evolution step, an
invariant of each kind, effect events as older versions wrote them, and records
that do not decode. `RowSamples` takes the tables through it with the code that
every app runs, one event at a time, so that each update and delete meets a
stored row.
`framework/jvm/resources/marcel-rows/samples.json` has the digests of each
entity, over its tables, indexes and stored values, and ships in the framework's
jar.
The stamp of the tables holds those digests with the Java version
(`StoredSamples`). A test fails when the file is not what the code stores, so a
change to it shows in a pull request that the next release rebuilds the tables
of every app.

**The digests are computed before the release, not at boot.** Computing them
took 2 to 3 s in a cold JVM, which every small app would pay at each start.

**A new sample rebuilds nothing.** `samples.json` keeps two digests of each
entity: its `current` one, and the `first`, from when the sample was added.
Tables stay while each sample they were computed with has the same current
digest, and each one added since still has its first. So a sample can be added
for something that the framework could not store before, or to cover more of what
it already does. If a later release changes it, an app that skipped the release
between them rebuilds too.

**A sample from before the change must show a changed value.** The first digest
of a sample that is added with the changed code already has the new value, and
would let the older tables through. When no sample has such a value, add one and
run `./generate-row-samples.sh` before the change, and run it again after. An
entity that leaves `samples.json` and comes back starts with a new first digest
too, so do not remove one that the framework can still store.

**A sample that no release has yet can start over.** When it is edited after a
run of the script, its first digest is that of the draft, and the check above
would refuse the tables of every app. Remove its entry from `samples.json` before
the next run. The script cannot do this, since it sees no difference between an
edited sample and a change that the sample shows on purpose.

**Another major version of Java rebuilds the tables once.** The samples are
computed on one version, and the text of a decimal number, for one, changed in
Java 19. An update within a major version leaves the tables alone.

**CI warns when row code changed and no digest did.** `check-row-samples.sh`
compares the pull request with a list of the files that decide a stored value.
It asks whether a sample is missing, also when the change only adds one, and
never fails over it. Of the 53 changes before this one, 16 touch such a file, all
but four of them while the tables were being built. A list that covered all that
the samples run would have warned on 19.

## What the samples do not show

- A framework, library or JVM function that only an app's `transformField`,
  `custom`, codec or invariant calls. The code of the app has its own digest,
  but the code it calls in a library no longer counts.
- A library version that the app chooses instead of the framework's.
- A value that no sample has.
- What the adoption of tables of other code (`TablesUpdate`) makes of a row. The
  samples only replay. `TablesAdoptionSpec` compares adopted rows with replayed
  ones, but a fix to the adoption does not repair the tables it already changed.

In these cases an app can keep rows that a replay would now compute otherwise.
The log stays right, and a change to a sample rebuilds the tables from it.
