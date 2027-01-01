# Vendored artifacts

Dependencies the framework needs that no public repository serves.
`maven/` is a Maven repository; `ivy/` holds the `ivy.xml` each module's
publisher wrote, for ivy-local. `project/FrameworkBuild.scala` resolves `maven/`
directly, and `scripts/framework-version.sh publish` copies both into every
repository it publishes the framework to.

## io.github.felipehummel::scala-js-snabbdom::0.4.1-marcel.2

Replaces `io.github.buntec::scala-js-snabbdom::0.2.0-M3`, which Tyrian 0.14.0
depends on: unkeyed children reconcile by position, so a sibling's tag change
no longer recreates later siblings. Since 0.3.0 it also patches faster, keeps a
thunk's key after it renders, and tracks attribute namespaces when hydrating.

Source: <https://github.com/felipehummel/scala-js-snabbdom>, tag `v0.4.0`, commit
`9dc40998d04123fda74cad8c2a31b87cfce1d779`. The local
[patch](snabbdom-preserve-live-value.patch) preserves native input validity by
skipping redundant value assignments on text inputs and text areas. The
[second patch](snabbdom-adopt-server-page.patch), new in 0.4.1-marcel.2, makes the
first render take over a page the server wrote instead of drawing it again;
`tools/server-page-browser/run.sh` checks it.
The vendor repository also keeps 0.4.0 and 0.4.1-marcel.1 for existing framework
versions that still resolve those artifacts.
Regenerate from a clean checkout of that commit:

```bash
git apply <path-to-snabbdom-preserve-live-value.patch>
git apply <path-to-snabbdom-adopt-server-page.patch>
sbt -Dsbt.ivy.home=<ivy> 'set ThisBuild / version := "0.4.1-marcel.2"' \
  'set snabbdom / publishTo := Some(MavenCache("vendor", file("<maven>")))' \
  'set snabbdom / Compile / packageDoc / publishArtifact := false' \
  snabbdom/publish snabbdom/publishLocal
```

Then copy `<maven>/` into `maven/` and
`<ivy>/local/io.github.felipehummel/scala-js-snabbdom_sjs1_3/0.4.1-marcel.2/ivys/ivy.xml`
into the same path under `ivy/`.

## org.typelevel::cats-effect::3.7.1.1-marcel

Replaces `org.typelevel::cats-effect::3.7.1` on the JVM. The
[patch](cats-effect/publish-before-unpark.patch) makes a compute thread publish
that it has woken another before it wakes it. Upstream does it after, and the
woken thread spins until then. When it takes the CPU of its waker it spins for a
whole time slice: with two CPUs, a third of the CPU time of commands.

Only `cats-effect_3` is rebuilt; its kernel and std modules, and Scala.js, stay on
3.7.1. The version sorts above 3.7.1, so it also wins over the one that the other
libraries ask for, and below 3.7.2.

cats-effect 3.7.2 still has the problem and wakes more threads, so do not move to it
without the patch. Drop this build once a release has the fix.

`cats-effect/build.sh` rebuilds the jars and the pom from the published 3.7.1, after
it checks that its compiler gives the published bytecode for the unpatched source.
It needs JDK 25. The `ivy.xml` is written by hand.
