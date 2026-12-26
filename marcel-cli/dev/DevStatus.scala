package marcel.cli.dev

import marcel.cli.workspace.WorkspaceLayout

import scala.annotation.tailrec

/** The answer of `marcel dev status`. */
enum DevStatus:
  case NotRunning
  case Settled(state: DevState, hasDevAccount: Boolean)

  def exitCode: Int = this match
    case NotRunning => 4
    case Settled(state, _) =>
      state.outcome match
        case DevOutcome.Ready => 0
        case DevOutcome.Failed(_) | DevOutcome.Building => 3

  override def toString: String = this match
    case NotRunning => "marcel dev is not running for this app. Start it with: marcel dev"
    case Settled(state, hasDevAccount) =>
      val verdict = state.outcome match
        case DevOutcome.Ready => List(s"Ready: ${state.url} runs the saved code.")
        case DevOutcome.Building => List("Building.")
        case DevOutcome.Failed(problems) => problems.map(_.toString)
      val account = Option.when(hasDevAccount)(s"To use the app, ${DevAccount.signInHint}.")
      (verdict ++ account ++ List(s"App log: ${state.logFile}")).mkString("\n")

object DevStatus:
  private val PollMillis = 200L
  private val StartMillis = 5000L

  /** Waits until the running `marcel dev` has handled every saved file. */
  def await(workspace: WorkspaceLayout): DevStatus =
    val directory = DevDirectory(workspace)
    val startDeadline = System.nanoTime() + StartMillis * 1000000L

    @tailrec
    def poll(): DevStatus =
      if !directory.isRunning then
        if System.nanoTime() > startDeadline then NotRunning
        else
          Thread.sleep(PollMillis)
          poll()
      else
        directory.readState().filter(isSettled) match
          case Some(state) => Settled(state, directory.hasDevAccount)
          case None =>
            Thread.sleep(PollMillis)
            poll()

    def isSettled(state: DevState): Boolean =
      state.outcome != DevOutcome.Building &&
        state.sources == SourceSnapshot.read(workspace).fingerprint

    poll()
