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

  def needsRestart(running: Option[AppVersion], next: AppVersion): Boolean =
    !running.exists(_.startup == next.startup)
