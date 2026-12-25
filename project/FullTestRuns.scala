import sbt.*
import sbt.Keys.*

/** Makes `test` run every selected suite: specs read files and environment sbt does not track. */
object FullTestRuns extends AutoPlugin:
  override def trigger = allRequirements
  override def requires = plugins.JvmPlugin

  override def projectSettings: Seq[Setting[?]] = Seq(
    Test / testQuick / testFilter := Def.uncached(selectedSuites)
  )

  // Reads `test` arguments as `testOnly` does: globs, and `-glob` exclusions.
  private def selectedSuites(arguments: Seq[String]): Seq[String => Boolean] =
    val (exclusions, inclusions) = arguments.partition(_.startsWith("-"))
    val excluded = exclusions.map(exclusion => GlobFilter(exclusion.drop(1)))
    def isKept(suite: String) = !excluded.exists(_.accept(suite))
    if inclusions.isEmpty then Seq(isKept)
    else
      inclusions
        .map(GlobFilter(_))
        .map(included => suite => included.accept(suite) && isKept(suite))
