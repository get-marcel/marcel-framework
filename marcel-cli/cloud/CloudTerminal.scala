package marcel.cli.cloud

import java.io.IOException
import java.net.{InetAddress, UnknownHostException}
import scala.concurrent.duration.{Deadline, FiniteDuration}
import scala.util.Properties

/** The person's side of a command: their machine, what they see, and the waits. */
trait CloudTerminal:
  /** Shown in the browser, so that the person recognizes this machine. */
  def deviceName: String
  def showLogin(login: DeviceLogin, address: CloudAddress): Unit
  def showStep(text: String): Unit

  /** The only time that the password is shown, before anyone knows whether it will be used. */
  def showAdministrator(email: String, password: AdministratorPassword): Unit
  def pause(duration: FiniteDuration): Unit

  /** A clock that never goes back, for limits on waits. */
  def now: Deadline

/** Writes to standard error, which leaves standard output to the command's result. */
object SystemCloudTerminal extends CloudTerminal:

  def deviceName: String =
    try InetAddress.getLocalHost.getHostName
    catch case _: UnknownHostException => "unnamed computer"

  def showLogin(login: DeviceLogin, address: CloudAddress): Unit =
    System.err.println(s"""Open ${login.verificationUri} and confirm this code:
                          |
                          |    ${login.userCode}
                          |
                          |Waiting for you to authorize it in the browser.""".stripMargin)
    if login.verificationUriComplete.startsWith(s"${address.value}/") then
      openBrowser(login.verificationUriComplete)

  def showStep(text: String): Unit = System.err.println(s"[deploy] $text")

  def showAdministrator(email: String, password: AdministratorPassword): Unit =
    System.err.println(
      s"""If this deploy creates the app's first administrator, it is $email, with this password:
         |
         |    ${password.value}
         |
         |It is shown only now. Keep it until a deploy succeeds and says whether it is in use.""".stripMargin
    )

  def pause(duration: FiniteDuration): Unit = Thread.sleep(duration.toMillis)

  def now: Deadline = Deadline.now

  // The printed address is enough where no browser opens, as over SSH.
  private def openBrowser(url: String): Unit =
    val opener = if Properties.isMac then "open" else "xdg-open"
    try
      ProcessBuilder(opener, url)
        .redirectOutput(ProcessBuilder.Redirect.DISCARD)
        .redirectError(ProcessBuilder.Redirect.DISCARD)
        .start(): Unit
    catch case _: IOException => ()
