package marcel.cli.dev

import marcel.cli.env.CliEnv
import marcel.cli.workspace.WorkspaceLayout

import java.io.IOException
import java.net.http.HttpClient
import java.net.{InetAddress, InetSocketAddress, ServerSocket}
import java.nio.channels.FileLock
import java.nio.file.{Files, Path}
import java.time.Duration
import java.util.UUID
import java.util.concurrent.atomic.AtomicReference
import scala.annotation.tailrec
import scala.util.Using

/** `marcel dev`: runs the app from its sources and updates it on every save. */
final class DevServer(workspace: WorkspaceLayout, port: Int, sdkRoot: Path):
  import DevServer.*

  private val directory = DevDirectory(workspace)
  private val url = s"http://localhost:$port/"
  private val client =
    DevAppClient(url, HttpClient.newBuilder().connectTimeout(Duration.ofSeconds(2)).build())
  private val bootstrapToken = UUID.randomUUID().toString
  private val build = DevBuild(
    workspace,
    directory,
    sdkRoot.resolve("infra/tailwind.sh"),
    sdkRoot.resolve("framework/.skeleton/tailwind.config.js")
  )
  // The shutdown hook reads it from its own thread.
  private val running = AtomicReference(Option.empty[RunningApp])

  /** Runs until the process is stopped; returns only to say why it could not start. */
  def run(): String =
    if !Files.isRegularFile(workspace.resolve(WorkspaceLayout.ProjectFile)) then
      s"${workspace.root} is not a Marcel app: it has no ${WorkspaceLayout.ProjectFile}"
    else
      directory.lock() match
        case None =>
          val address = directory.readState().fold("")(state => s" at ${state.url}")
          s"This app is already running$address. `marcel dev status` says how it is."
        case Some(held) => runHolding(held)

  private def runHolding(held: FileLock): String =
    directory.leftoverApp().foreach(AppProcess.stop)
    if !isPortFree then
      held.channel().close()
      s"Port $port is in use. Choose another one: marcel dev --port ${port + 1}"
    else
      prepare()
      // The hook also keeps the lock reachable: a collected one is released.
      Runtime.getRuntime.addShutdownHook(
        Thread { () =>
          stopApp()
          held.channel().close()
        }
      )
      say("building the app (the first build downloads libraries and can take minutes)")
      watch(SourceSnapshot.read(workspace), BuiltParts(), served = None)

  private def prepare(): Unit =
    directory.deleteState()
    directory.createAuthSecret()
    val _ = Files.deleteIfExists(directory.log)

  private def isPortFree: Boolean =
    try
      Using.resource(ServerSocket()) { socket =>
        socket.setReuseAddress(true)
        socket.bind(InetSocketAddress(InetAddress.getLoopbackAddress, port))
      }
      true
    catch case _: IOException => false

  @tailrec
  private def watch(
      snapshot: SourceSnapshot,
      previous: BuiltParts,
      served: Option[Fingerprint]
  ): Nothing =
    val startedAt = System.nanoTime()
    val isAccountKnown = served.isDefined && directory.hasDevAccount
    publish(snapshot, served, DevOutcome.Building)
    val (parts, built) = build.update(snapshot, previous)
    val outcome = built.flatMap(serve(snapshot, _))
    val nowServed = outcome.fold(_ => served, _ => Some(snapshot.fingerprint))
    publish(
      snapshot,
      nowServed,
      outcome.fold(DevOutcome.Failed(_), _ => DevOutcome.Ready)
    )
    outcome match
      case Left(problems) => sayFailed(problems)
      case Right(()) =>
        val seconds = (System.nanoTime() - startedAt) / 1e9
        say(f"ready at $url ($seconds%.1f s)")
        if directory.hasDevAccount && !isAccountKnown then say(DevAccount.signInHint)
        running.get.foreach(_.process.echoOutput())
    val next = awaitChange(snapshot, nowServed)
    say(s"rebuilding: ${summary(next.changedSince(snapshot))}")
    watch(next, parts, nowServed)

  private def serve(snapshot: SourceSnapshot, app: BuiltApp): Either[List[DevProblem], Unit] =
    val needsRestart =
      !running.get.exists(current =>
        current.startupSources == snapshot.startupFingerprint && current.process.isAlive
      )
    if needsRestart then stopApp()
    WebDirectory.sync(
      workspace.resolve("web"),
      Map("app.js" -> app.pageScript, "app.css" -> app.stylesheet),
      directory.web
    )
    if needsRestart then startApp(snapshot, app) else Right(())

  private def startApp(snapshot: SourceSnapshot, app: BuiltApp): Either[List[DevProblem], Unit] =
    val process = AppProcess.start(launch(app))
    directory.recordApp(process.handle)
    running.set(Some(RunningApp(process, snapshot.startupFingerprint)))
    if awaitAnswer(process) then
      build.deleteUnused(app)
      if client.createFirstAdmin(bootstrapToken) then directory.recordDevAccount()
      Right(())
    else
      stopApp()
      Left(List(DevProblem(DevStep.StartApp, process.finalOutput)))

  @tailrec
  private def awaitAnswer(process: AppProcess, attemptsLeft: Int = StartAttempts): Boolean =
    if !process.isAlive || attemptsLeft == 0 then false
    else if client.isAnswering then true
    else
      Thread.sleep(PollMillis)
      awaitAnswer(process, attemptsLeft - 1)

  private def stopApp(): Unit =
    running.get.foreach(_.process.stop())
    running.set(None)

  private def launch(app: BuiltApp): AppLaunch =
    AppLaunch(
      classpath = app.serverClasspath,
      environment = Map(
        "MARCEL_HOST" -> "127.0.0.1",
        "MARCEL_PORT" -> port.toString,
        "MARCEL_APP_NAME" -> workspace.root.getFileName.toString,
        "MARCEL_APP_PUBLIC_URL" -> url,
        "MARCEL_WEB_DIR" -> directory.web.toString,
        "MARCEL_DB_PATH" -> directory.database.toString,
        "MARCEL_FILE_STORAGE_ROOT" -> directory.uploads.toString,
        "MARCEL_AUTH_SECRET_PATH" -> directory.authSecret.toString,
        "MARCEL_BOOTSTRAP_TOKEN" -> bootstrapToken,
        "MARCEL_PROMOTION" -> "at-boot"
      ),
      removedVariables = CliEnv.names().filter(isDeploymentVariable),
      log = directory.log
    )

  /** The next saved state, once no file has changed for a moment. */
  @tailrec
  private def awaitChange(current: SourceSnapshot, served: Option[Fingerprint]): SourceSnapshot =
    Thread.sleep(PollMillis)
    reportStoppedApp(current, served)
    val latest = SourceSnapshot.read(workspace)
    if latest == current then awaitChange(current, served) else settled(latest)

  @tailrec
  private def settled(snapshot: SourceSnapshot): SourceSnapshot =
    Thread.sleep(PollMillis)
    val latest = SourceSnapshot.read(workspace)
    if latest == snapshot then snapshot else settled(latest)

  private def reportStoppedApp(snapshot: SourceSnapshot, served: Option[Fingerprint]): Unit =
    running.get
      .filterNot(_.process.isAlive)
      .foreach { stopped =>
        running.set(None)
        val problems = List(DevProblem(DevStep.RunApp, stopped.process.finalOutput))
        publish(snapshot, served, DevOutcome.Failed(problems))
        sayFailed(problems)
      }

  private def publish(
      snapshot: SourceSnapshot,
      served: Option[Fingerprint],
      outcome: DevOutcome
  ): Unit =
    directory.writeState(
      DevState(url, directory.log.toString, snapshot.fingerprint, served, outcome)
    )

  private def sayFailed(problems: List[DevProblem]): Unit =
    problems.foreach(problem => say(problem.toString))
    if running.get.exists(_.process.isAlive) then
      say(s"$url still runs the last version that worked. Save a fix to update it.")
    else say("the app is not running. Save a fix to start it.")

object DevServer:
  val DefaultPort = 8080
  private val PollMillis = 250L
  private val StartAttempts = 480
  private val ListedChanges = 3

  private final case class RunningApp(process: AppProcess, startupSources: Fingerprint)

  // A production bucket in the shell must never receive development data.
  private[dev] def isDeploymentVariable(name: String): Boolean =
    name.startsWith("MARCEL_S3_") ||
      Set("MARCEL_REQUIRE_PUBLISHED_INDEX", "MARCEL_AUTH_SECRET", "MARCEL_BOOTSTRAP_TOKEN_PATH")
        .contains(name)

  private[dev] def summary(paths: List[String]): String =
    val hidden = paths.size - ListedChanges
    paths.take(ListedChanges).mkString(", ") + (if hidden > 0 then s" and $hidden more" else "")

  private def say(message: String): Unit = println(s"[marcel dev] $message")
