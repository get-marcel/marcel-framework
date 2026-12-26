package marcel.cli.dev

import io.circe.Codec

/** One step of a development build that can stop it. */
enum DevStep(val description: String) derives Codec.AsObject:
  case CompileServer extends DevStep("The server does not compile")
  case BuildPage extends DevStep("The page does not compile")
  case BuildStyle extends DevStep("The CSS does not build")
  case StartApp extends DevStep("The app does not start")
  case RunApp extends DevStep("The app stopped")

final case class DevProblem(step: DevStep, output: String) derives Codec.AsObject:
  override def toString: String = s"${step.description}:\n$output"

enum DevOutcome derives Codec.AsObject:
  case Building
  case Ready
  case Failed(problems: List[DevProblem])

/** What a running `marcel dev` tells `marcel dev status` and the open pages.
  *
  * @param sources
  *   the saved files the outcome answers for
  * @param served
  *   the saved files the running app was made from, once one has started
  */
final case class DevState(
    url: String,
    logFile: String,
    sources: Fingerprint,
    served: Option[Fingerprint],
    outcome: DevOutcome
) derives Codec.AsObject
