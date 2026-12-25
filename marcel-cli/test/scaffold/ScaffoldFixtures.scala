package marcel.cli.scaffold

import marcel.cli.report.*
import munit.Assertions.assert
import munit.Location

import java.nio.file.{Files, Path, StandardCopyOption}

object ScaffoldFixtures:

  /** The scaffold's changes, failing when it skipped an edit it should make. */
  def cleanScaffold(outcome: ScaffoldOutcome)(using Location): List[FileChange] =
    assert(outcome.issues.isEmpty, s"scaffold skipped edits: ${outcome.issues}")
    outcome.changes

  /** `copySource` with both names the role copy could take already declared and listed. */
  def crowdedCopy(copySource: String): String =
    val crowded = copySource.replace(
      "  val definitions = CopyCatalog.complete[Schema](\n",
      "  val appScope = copy(\"Scope\")\n  val appScopeCopy = copy(\"Scope copy\")\n\n" +
        "  val definitions = CopyCatalog.complete[Schema](\n    appScope,\n    appScopeCopy,\n"
    )
    assert(crowded != copySource, s"no catalog to crowd in:\n$copySource")
    crowded

  def copyTree(source: Path, target: Path): Unit =
    val stream = Files.walk(source)
    try
      stream.forEach { path =>
        val destination = target.resolve(source.relativize(path).toString)
        if Files.isDirectory(path) then Files.createDirectories(destination): Unit
        else
          Files.createDirectories(destination.getParent): Unit
          Files.copy(
            path,
            destination,
            StandardCopyOption.REPLACE_EXISTING
          ): Unit
      }
    finally stream.close()
