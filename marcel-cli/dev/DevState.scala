package marcel.cli.dev

import cats.data.NonEmptyList
import io.circe.Codec

enum DevStep(val description: String) derives Codec.AsObject:
  case CompileServer extends DevStep("The server does not compile")
  case BuildPage extends DevStep("The page does not compile")
  case BuildStyle extends DevStep("The CSS does not build")
  case RunBuild extends DevStep("The build could not finish. Save any file to try again")
  case StartApp extends DevStep("The app does not start")
  case RunApp extends DevStep("The app stopped")

final case class DevProblem(step: DevStep, output: String) derives Codec.AsObject:
  override def toString: String = s"${step.description}:\n$output"

enum DevOutcome derives Codec.AsObject:
  case Building

  /** @param translationFindings
    *   what `marcel build` would refuse in the app's translations
    */
  case Ready(translationFindings: List[String])
  case Failed(problems: NonEmptyList[DevProblem])

/** What a running `marcel dev` tells `marcel dev status` and the open pages.
  *
  * @param sources
  *   the saved files the outcome answers for
  * @param served
  *   the saved files the running app was made from, while one runs
  */
final case class DevState(
    url: String,
    logFile: String,
    sources: Fingerprint,
    served: Option[Fingerprint],
    outcome: DevOutcome
) derives Codec.AsObject
