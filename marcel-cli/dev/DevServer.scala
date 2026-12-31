package marcel.cli.dev

import cats.data.NonEmptyList
import marcel.cli.compile.ScalaCliCompiler
import marcel.cli.env.CliEnv
import marcel.cli.i18n.AppCopyReader
import marcel.cli.workspace.WorkspaceLayout
import marcel.effects.LocalFileStorage
import marcel.server.{
  AppEnv,
  AppPublicUrlEnv,
  AuthSecretSource,
  BootstrapTokenSource,
  StaticPageReload
}

import java.io.IOException
import java.net.http.HttpClient
import java.net.{InetSocketAddress, Socket}
import java.nio.channels.FileLock
import java.nio.file.{Files, Path}
import java.util.UUID
import java.util.concurrent.Executors
import java.util.concurrent.atomic.AtomicReference
import java.util.concurrent.locks.ReentrantLock
import scala.annotation.tailrec
import scala.util.Using
import scala.util.control.NonFatal

/** `marcel dev`: runs the app from its sources and updates it on every save. */
final class DevServer(workspace: WorkspaceLayout, port: Int, sdkRoot: Path, httpClient: HttpClient):
  import DevServer.*

  private val directory = DevDirectory(workspace)
  private val url = s"http://localhost:$port/"
  private val client = DevAppClient(url, httpClient)
  private val bootstrapToken = UUID.randomUUID().toString
  private val build = DevBuild(
    workspace,
    directory,
    sdkRoot.resolve("infra/tailwind.sh"),
    sdkRoot.resolve("framework/.skeleton/tailwind.config.js")
  )
  private val deploymentVariables = CliEnv.names().filter(isDeploymentVariable)
  private val views = DevViews(
    directory.viewsJar,
    DevViewsBuild(
      workspace,
      directory.viewsScratch,
      sdkRoot.resolve("infra/compile-views.sh"),
      deploymentVariables
    ).jarOf,
    () => SourceSnapshot.read(workspace).fingerprintOf(BuildPart.Page)
  )
  private val translations =
    DevTranslations(workspace, directory, AppCopyReader.readClasspath(_, deploymentVariables))
  private val running = AtomicReference(Option.empty[RunningApp])
  // Held to start or stop the app and to write its state.
  private val appLock = ReentrantLock()

  /** Runs until the process is stopped; returns only to say why it could not start. */
  def run(): DevRefusal =
    val lock = directory.lock()
    directory.deleteStartingMark()
    lock match
      case None => DevRefusal.AlreadyRunning(directory.readState().map(_.url))
      case Some(held) => runHolding(held)

  private def runHolding(held: FileLock): DevRefusal =
    // `marcel dev status` trusts the state while the lock is held.
    directory.deleteState()
    directory.leftoverApp().foreach(AppProcess.stop)
    if isPortInUse then refuse(held, DevRefusal.PortInUse(port))
    else if !hasWrittenProject() then refuse(held, DevRefusal.ProjectNotWritten)
    else
      prepare()
      // The hook also keeps the lock reachable: a collected one is released.
      Runtime.getRuntime.addShutdownHook(Thread(() => shutDown(held)))
      say("building the app (the first build downloads libraries and can take minutes)")
      watch(SourceSnapshot.read(workspace), BuiltParts())

  private def refuse(held: FileLock, refusal: DevRefusal): DevRefusal =
    held.channel().close()
    refusal

  private def shutDown(held: FileLock): Unit =
    // Never released, so the loop starts nothing and writes no state now.
    appLock.lock()
    directory.deleteState()
    stopApp()
    held.channel().close()

  private def prepare(): Unit =
    ScalaCliCompiler.cleanupBestEffort(directory.build)
    directory.createAuthSecret()
    val _ = Files.deleteIfExists(directory.log)

  // Another run may be reading these files until this one holds the app.
  private def hasWrittenProject(): Boolean =
    ProcessBuilder(
      "bash",
      sdkRoot.resolve("infra/app-sdk/write-project.sh").toString,
      workspace.root.toString
    ).inheritIO().start().waitFor() == 0

  private def isPortInUse: Boolean = LoopbackAddresses.exists(isListening)

  // On macOS a bind can succeed on a port that another server listens on.
  private def isListening(address: String): Boolean =
    try
      Using.resource(Socket())(_.connect(InetSocketAddress(address, port), ConnectMillis))
      true
    catch case _: IOException => false

  @tailrec
  private def watch(snapshot: SourceSnapshot, previous: BuiltParts): Nothing =
    val startedAt = System.nanoTime()
    val isAccountKnown = runningVersion.isDefined && directory.hasDevAccount
    publish(snapshot, DevOutcome.Building)
    val (parts, outcome) = update(snapshot, previous)
    publish(
      snapshot,
      outcome.fold(DevOutcome.Failed(_), ready => DevOutcome.Ready(ready.translationFindings))
    )
    outcome match
      case Left(problems) => sayFailed(problems)
      case Right(ready) =>
        val seconds = (System.nanoTime() - startedAt) / 1e9
        say(f"ready at $url ($seconds%.1f s)")
        if directory.hasDevAccount && !isAccountKnown then say(DevAccount.signInHint)
        if ready.translationFindings.nonEmpty then
          say("the translations are not complete: marcel dev status lists what is missing")
        running.get.foreach(_.process.echoOutput())
        views.buildAfterwards(ready.app)(say)
    val next = awaitChange(snapshot, outcome.fold(_.toList, _ => Nil))
    say(s"rebuilding: ${summary(next.changedSince(snapshot))}")
    watch(next, parts)

  private def update(
      snapshot: SourceSnapshot,
      previous: BuiltParts
  ): (BuiltParts, Either[NonEmptyList[DevProblem], ReadyApp]) =
    try
      val (parts, built) = build.update(snapshot, previous)
      parts -> built.flatMap { app =>
        views.withdrawUnlessFrom(app)
        serveWithFindings(AppVersion.of(snapshot), app)
      }
    catch
      case NonFatal(error) =>
        BuiltParts() -> Left(NonEmptyList.one(DevProblem(DevStep.RunBuild, error.toString)))

  // Reading the app's texts starts a process, so it runs beside the start.
  private def serveWithFindings(
      version: AppVersion,
      app: BuiltApp
  ): Either[NonEmptyList[DevProblem], ReadyApp] =
    Using.resource(Executors.newVirtualThreadPerTaskExecutor()) { executor =>
      val checking = executor.submit(() => translations.findings(app.server))
      serve(version, app).map(_ => ReadyApp(app, checking.get()))
    }

  private def runningVersion: Option[AppVersion] =
    running.get.filter(_.process.isAlive).map(_.version)

  private def serve(version: AppVersion, app: BuiltApp): Either[NonEmptyList[DevProblem], Unit] =
    val needsRestart = AppVersion.needsRestart(runningVersion, version)
    if needsRestart then stopApp()
    WebDirectory.sync(
      workspace.resolve("web"),
      Map(
        "app.js" -> app.page.output,
        "app.css" -> app.style.output,
        StaticPageReload.ScriptPath -> directory.writeReloadScript()
      ),
      directory.web
    )
    if needsRestart then
      if isPortInUse then
        val refusal = DevRefusal.PortInUse(port)
        Left(NonEmptyList.one(DevProblem(DevStep.StartApp, refusal.toString)))
      else startApp(version, app)
    else
      val _ = running.updateAndGet(_.map(_.copy(version = version)))
      Right(())

  private def startApp(version: AppVersion, app: BuiltApp): Either[NonEmptyList[DevProblem], Unit] =
    val process = holdingApp {
      val started = AppProcess.start(launch(app))
      running.set(Some(RunningApp(started, version)))
      directory.recordApp(started.handle)
      started
    }
    if awaitAnswer(process) then
      build.deleteUnused(app)
      if client.createFirstAdmin(bootstrapToken) then directory.recordDevAccount()
      Right(())
    else
      stopApp()
      Left(NonEmptyList.one(DevProblem(DevStep.StartApp, process.finalOutput)))

  @tailrec
  private def awaitAnswer(process: AppProcess, attemptsLeft: Int = StartAttempts): Boolean =
    if !process.isAlive || attemptsLeft == 0 then false
    else if client.servedState.exists(directory.readState().contains) then true
    else
      Thread.sleep(PollMillis)
      awaitAnswer(process, attemptsLeft - 1)

  private def stopApp(): Unit = holdingApp {
    running.getAndSet(None).foreach(_.process.stop())
  }

  private def holdingApp[A](action: => A): A =
    appLock.lock()
    try action
    finally appLock.unlock()

  private def launch(app: BuiltApp): AppLaunch =
    AppLaunch(
      classpath = app.server.output,
      environment = appEnvironment,
      removedVariables = deploymentVariables,
      log = directory.log
    )

  private def appEnvironment: Map[String, String] = Map(
    AppEnv.EnvHost -> "127.0.0.1",
    AppEnv.EnvPort -> port.toString,
    AppEnv.EnvAppName -> workspace.root.getFileName.toString,
    AppPublicUrlEnv.EnvAppPublicUrl -> url,
    AppEnv.EnvWebDir -> directory.web.toString,
    AppEnv.EnvViewsJar -> directory.viewsJar.toString,
    AppEnv.EnvDbPath -> directory.database.toString,
    LocalFileStorage.EnvRoot -> directory.uploads.toString,
    AuthSecretSource.EnvSecretPath -> directory.authSecret.toString,
    BootstrapTokenSource.EnvBootstrapToken -> bootstrapToken,
    AppEnv.EnvPromotion -> "at-boot"
  )

  @tailrec
  private def awaitChange(
      current: SourceSnapshot,
      reported: List[DevProblem]
  ): SourceSnapshot =
    Thread.sleep(PollMillis)
    reportStoppedApp(current, reported)
    val latest = SourceSnapshot.read(workspace)
    val next = if latest == current then current else settled(latest)
    if next == current then awaitChange(current, reported) else next

  // A save can write several files, so two equal reads end it.
  @tailrec
  private def settled(snapshot: SourceSnapshot): SourceSnapshot =
    Thread.sleep(PollMillis)
    val latest = SourceSnapshot.read(workspace)
    if latest == snapshot then snapshot else settled(latest)

  private def reportStoppedApp(snapshot: SourceSnapshot, reported: List[DevProblem]): Unit =
    running.get
      .filterNot(_.process.isAlive)
      .foreach { stopped =>
        running.set(None)
        val stop = DevProblem(DevStep.RunApp, stopped.process.finalOutput)
        publish(snapshot, DevOutcome.Failed(NonEmptyList.ofInitLast(reported, stop)))
        sayFailed(NonEmptyList.one(stop))
      }

  private def publish(snapshot: SourceSnapshot, outcome: DevOutcome): Unit = holdingApp {
    val served = runningVersion.map(_.sources)
    directory.writeState(
      DevState(url, directory.log.toString, snapshot.fingerprint, served, outcome)
    )
  }

  private def sayFailed(problems: NonEmptyList[DevProblem]): Unit =
    problems.toList.foreach(problem => say(problem.toString))
    if runningVersion.isDefined then
      say(s"$url still runs the last version that worked. Save a fix to update it.")
    else say("the app is not running. Save a fix to start it.")

object DevServer:
  val DefaultPort = 8080
  private val PollMillis = 250L
  private val StartAttempts = 480
  private val ListedChanges = 3
  private val LoopbackAddresses = List("127.0.0.1", "::1")
  private val ConnectMillis = 500

  private final case class ReadyApp(app: BuiltApp, translationFindings: List[String])

  private final case class RunningApp(process: AppProcess, version: AppVersion)

  // App code in development must not read or reach what belongs to production.
  private[dev] def isDeploymentVariable(name: String): Boolean =
    name.startsWith("MARCEL_S3_") ||
      Set(
        AppEnv.EnvRequirePublishedIndex,
        AuthSecretSource.EnvSecret,
        BootstrapTokenSource.EnvBootstrapTokenPath,
        CliEnv.CloudTokenVariable
      ).contains(name)

  private[dev] def summary(paths: List[String]): String =
    val hidden = paths.size - ListedChanges
    paths.take(ListedChanges).mkString(", ") + (if hidden > 0 then s" and $hidden more" else "")

  private def say(message: String): Unit = println(s"[marcel dev] $message")
