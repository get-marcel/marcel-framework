package marcel.cli.dev

/** The saved files an app was made from.
  *
  * @param startup
  *   those the server reads only when it starts
  */
final case class AppVersion(sources: Fingerprint, startup: Fingerprint)

object AppVersion:
  def of(snapshot: SourceSnapshot): AppVersion =
    AppVersion(snapshot.fingerprint, snapshot.startupFingerprint)

  /** Whether `next` needs a new process, given the version that runs now, if any. */
  def needsRestart(running: Option[AppVersion], next: AppVersion): Boolean =
    !running.exists(_.startup == next.startup)
