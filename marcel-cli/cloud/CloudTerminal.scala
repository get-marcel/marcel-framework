package marcel.cli.cloud

import java.io.IOException
import scala.concurrent.duration.FiniteDuration
import scala.util.Properties

/** The person's side of a sign-in: what they see, and the wait for them. */
trait CloudTerminal:
  def showLogin(login: DeviceLogin, address: CloudAddress): Unit
  def pause(duration: FiniteDuration): Unit

/** Writes to standard error, which leaves standard output to the command's result. */
object SystemCloudTerminal extends CloudTerminal:

  def showLogin(login: DeviceLogin, address: CloudAddress): Unit =
    System.err.println(s"""Open ${login.verificationUri} and confirm this code:
                          |
                          |    ${login.userCode}
                          |
                          |Waiting for you to authorize it in the browser.""".stripMargin)
    if login.verificationUriComplete.startsWith(s"${address.value}/") then
      openBrowser(login.verificationUriComplete)

  def pause(duration: FiniteDuration): Unit = Thread.sleep(duration.toMillis)

  // The printed address is enough where no browser opens, as over SSH.
  private def openBrowser(url: String): Unit =
    val opener = if Properties.isMac then "open" else "xdg-open"
    try
      ProcessBuilder(opener, url)
        .redirectOutput(ProcessBuilder.Redirect.DISCARD)
        .redirectError(ProcessBuilder.Redirect.DISCARD)
        .start(): Unit
    catch case _: IOException => ()
