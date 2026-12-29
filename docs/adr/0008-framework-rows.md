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
(`SampleSchema`). `RowSamples` replays it through the code that every app runs,
with every kind of field, event and evolution step, an invariant of each kind,
and records that do not decode. `framework/jvm/resources/marcel-rows/samples.json` has one digest per entity,
over its tables, indexes and stored values, and ships in the framework's jar.
The stamp of the tables holds those digests with the Java version
(`FrameworkRows`). A test fails when the file is not what the code stores, so a
change to it shows in a pull request that the next release rebuilds the tables
of every app.

**The digests are computed before the release, not at boot.** Computing them
took 2 to 3 s in a cold JVM, which every small app would pay at each start.

**A new sample rebuilds nothing.** Tables stay while each sample they were
computed with has the same digest. So a sample can be added for something that
the framework could not store before, or to cover more of what it already does.
When a change alters what is stored, an existing sample must show it: a new one
would let the older tables through.

**Another major version of Java rebuilds the tables once.** The samples are
computed on one version, and the text of a decimal number, for one, changed in
Java 19. An update within a major version leaves the tables alone.

**CI warns when row code changed and no digest did.** `check-row-samples.sh`
compares the pull request with a list of the files that decide a stored value.
It asks whether a sample is missing and never fails. Of the 53 changes before
this one, 13 touch such a file, all but four of them while the tables were being
built. A list that covered all that the samples run would have warned on 19.

## What the samples do not show

- A framework, library or JVM function that only an app's `transformField`,
  `custom`, codec or invariant calls. The code of the app has its own digest,
  but the code it calls in a library no longer counts.
- A library version that the app chooses instead of the framework's.
- A value that no sample has.

In these cases an app can keep rows that a replay would now compute otherwise.
The log stays right, and a change to a sample rebuilds the tables from it.
