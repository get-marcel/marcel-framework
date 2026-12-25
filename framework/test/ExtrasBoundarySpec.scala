package marcel.test

import munit.FunSuite

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}
import scala.jdk.CollectionConverters.*

/** The `marcel-extras` package boundary, as a scan over the framework sources.
  *
  * Extras live inside the framework build today because there is too little of them to justify
  * their own published artifact. The boundary is what keeps the eventual extraction a MOVE rather
  * than a rewrite, and nothing in the compiler enforces it while the sources share one project — so
  * it is enforced here.
  */
class ExtrasBoundarySpec extends FunSuite:

  private val repoRoot: Path =
    val cwd = Paths.get("").toAbsolutePath
    if Files.exists(cwd.resolve("framework/shared/extras/calendar/CalendarLinks.scala")) then cwd
    else fail(s"could not resolve repo root from cwd=$cwd")

  private val extrasRoot: Path = repoRoot.resolve("framework/shared/extras")

  private val coreRoots: List[Path] =
    List("framework/shared", "framework/jvm", "framework/js").map(repoRoot.resolve)

  private def scalaFilesUnder(root: Path): List[Path] =
    val walk = Files.walk(root)
    try
      walk
        .iterator()
        .asScala
        .filter(path => Files.isRegularFile(path) && path.toString.endsWith(".scala"))
        .toList
        .sortBy(_.toString)
    finally walk.close()

  private def read(path: Path): String = Files.readString(path, StandardCharsets.UTF_8)

  private def relative(path: Path): String = repoRoot.relativize(path).toString

  private val extrasFiles: List[Path] = scalaFilesUnder(extrasRoot)

  // The optional `_root_.` prefix matters: without it `import _root_.com.vendor.Client` would slip
  // a third-party dependency past the scan.
  private val importedRoot = """(?m)^\s*import\s+(?:_root_\.)?([A-Za-z][A-Za-z0-9_]*)""".r

  test("the extras tree exists and is populated (a vacuous guard is worse than no guard)"):
    assert(Files.isDirectory(extrasRoot), s"missing ${relative(extrasRoot)} — did the layout move?")
    assert(extrasFiles.nonEmpty, s"no .scala sources under ${relative(extrasRoot)}")
    coreRoots.foreach(root =>
      assert(Files.isDirectory(root), s"missing core root ${relative(root)} — did the layout move?")
    )

  test("every extras source declares a marcel.extras.<area> package"):
    val misplaced = extrasFiles.filterNot(path =>
      read(path).linesIterator.exists(line => line.trim.startsWith("package marcel.extras."))
    )
    assertEquals(misplaced.map(relative), Nil)

  test("core never depends on marcel.extras"):
    // Rule 1. If the core needed an extra, it would not be an extra: the core is the set of
    // boundaries EVERY app crosses, and extracting the package later must not break the runtime.
    val offenders = coreRoots
      .flatMap(scalaFilesUnder)
      .filterNot(_.startsWith(extrasRoot))
      .filter(path => read(path).contains("marcel.extras"))
    assertEquals(
      offenders.map(relative),
      Nil,
      "core framework sources must not reference marcel.extras"
    )

  test("extras depend only on the public core API and the standard library"):
    // Rule 2. Anything else becomes a dependency of the future standalone
    // `dev.marcel::marcel-extras` artifact, which is the cost this boundary exists to avoid.
    val allowedRoots = Set("marcel", "java", "scala")
    val offenders = extrasFiles.flatMap(path =>
      importedRoot
        .findAllMatchIn(read(path))
        .map(_.group(1))
        .filterNot(allowedRoots.contains)
        .map(root => s"${relative(path)}: import $root...")
        .toList
    )
    assertEquals(offenders, Nil, s"extras may only import ${allowedRoots.toList.sorted}")
