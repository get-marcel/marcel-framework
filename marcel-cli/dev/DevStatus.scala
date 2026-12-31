package marcel.cli.dev

import cats.data.NonEmptyList
import marcel.cli.report.ContractReport
import marcel.cli.workspace.WorkspaceLayout

import scala.annotation.tailrec

enum DevStatus:
  case NotRunning
  case Ready(
      url: String,
      hasDevAccount: Boolean,
      logFile: String,
      translations: TranslationProblems
  )
  case Failed(problems: NonEmptyList[DevProblem], logFile: String)

  def exitCode: Int = this match
    case Ready(_, _, _, _) => 0
    case Failed(_, _) => 3
    case NotRunning => 7

  override def toString: String = this match
    case NotRunning => "marcel dev is not running for this app. Start it with: marcel dev"
    case Ready(url, hasDevAccount, logFile, translations) =>
      val account = Option.when(hasDevAccount)(s"To use the app, ${DevAccount.signInHint}.")
      (List(s"Ready: $url runs the saved code.") ++ account ++ List(s"App log: $logFile") ++
        DevStatus.translationLines(translations)).mkString("\n")
    case Failed(problems, logFile) =>
      (problems.toList.map(_.toString) :+ s"App log: $logFile").mkString("\n")

object DevStatus:
  private val PollMillis = 200L
  private val StartMillis = 5000L
  private val ListedFindings = 20

  private def translationLines(translations: TranslationProblems): List[String] =
    translations match
      case TranslationProblems.TextsUnreadable(reason) =>
        List("marcel build will refuse this app, because its texts cannot be read:", s"  $reason")
      case TranslationProblems.Findings(Nil) => Nil
      case TranslationProblems.Findings(errors) =>
        val hidden = errors.size - ListedFindings
        List(s"marcel build will refuse this app until these are fixed (${errors.size}):") ++
          errors.take(ListedFindings).flatMap(ContractReport.issueLines) ++
          Option.when(hidden > 0)(s"  and $hidden more: marcel i18n check lists them all")

  /** The answer `state` holds; none while the app builds. */
  def of(state: DevState, hasDevAccount: Boolean): Option[DevStatus] = state.outcome match
    case DevOutcome.Building => None
    case DevOutcome.Ready(translations) =>
      Some(Ready(state.url, hasDevAccount, state.logFile, translations))
    case DevOutcome.Failed(problems) => Some(Failed(problems, state.logFile))

  /** Waits until `marcel dev` has started and handled every saved file. */
  def await(workspace: WorkspaceLayout): DevStatus =
    val directory = DevDirectory(workspace)
    val startDeadline = System.nanoTime() + StartMillis * 1000000L

    def current(): Option[DevStatus] =
      // A run holds the app before it stops being a starting one.
      val isStarting = directory.isStarting
      if directory.isRunning then
        directory
          .readState()
          .filter(_.sources == SourceSnapshot.read(workspace).fingerprint)
          .flatMap(of(_, directory.hasDevAccount))
      else Option.when(!isStarting && System.nanoTime() > startDeadline)(NotRunning)

    @tailrec
    def poll(): DevStatus =
      Thread.sleep(PollMillis)
      current() match
        case Some(status) => status
        case None => poll()

    current().getOrElse {
      System.err.println("Waiting for marcel dev. A first build can take minutes.")
      poll()
    }
