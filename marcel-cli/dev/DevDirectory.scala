package marcel.cli.dev

import io.circe.Codec
import io.circe.parser.decode
import io.circe.syntax.*
import marcel.cli.i18n.{AppCopyReader, I18nFailure}
import marcel.cli.workspace.WorkspaceLayout
import marcel.i18n.AppCopy

import java.nio.channels.{FileChannel, FileLock, OverlappingFileLockException}
import java.nio.file.{Files, NoSuchFileException, Path, StandardOpenOption}
import java.security.SecureRandom
import java.time.{Duration, Instant}
import scala.jdk.OptionConverters.*

/** `data/dev/`: the development app's data, log and built files. */
final class DevDirectory(workspace: WorkspaceLayout):
  import DevDirectory.*

  val root: Path = workspace.resolve(Location)
  val database: Path = root.resolve("app.db")
  val uploads: Path = root.resolve("files")
  val authSecret: Path = root.resolve("auth-secret")
  val log: Path = root.resolve("app.log")
  val build: Path = root.resolve("build")
  val web: Path = root.resolve("web")
  val viewsJar: Path = build.resolve("views.jar")
  // scala-cli compiles any copy of the sources outside a dot folder.
  val viewsScratch: Path = build.resolve(".views")
  private val accountMarker: Path = root.resolve("account-created")
  private val processFile: Path = root.resolve("app-process.json")
  private val lockFile: Path = root.resolve("lock")
  private val startingFile: Path = root.resolve("starting-pid")
  private val appCopyFile: String = s"$Location/build/app-copy.json"
  private val stateFile: String = s"$Location/web/${ReloadScript.StatePath}"

  /** The [[ReloadScript]] as a file, for the pages that do not load the app's script. */
  def writeReloadScript(): Path =
    Files.writeString(Files.createDirectories(build).resolve("reload.js"), ReloadScript.line)

  /** Holds the app for this process until it exits; `None` when another does. */
  def lock(): Option[FileLock] =
    val _ = Files.createDirectories(root)
    // `marcel dev status` holds the lock for an instant when it looks.
    LazyList
      .continually(tryLock(isShared = false))
      .take(LockAttempts)
      .tapEach(held => if held.isEmpty then Thread.sleep(LockRetryMillis))
      .collectFirst { case Some(held) => held }

  private def tryLock(isShared: Boolean): Option[FileLock] =
    val channel = FileChannel.open(
      lockFile,
      StandardOpenOption.CREATE,
      StandardOpenOption.READ,
      StandardOpenOption.WRITE
    )
    val held =
      try Option(channel.tryLock(0L, Long.MaxValue, isShared))
      catch case _: OverlappingFileLockException => None
    if held.isEmpty then channel.close()
    held

  def isRunning: Boolean =
    Files.exists(lockFile) && tryLock(isShared = true).fold(true) { held =>
      held.channel().close()
      false
    }

  /** Whether a run that does not hold the app yet is on its way to it. */
  def isStarting: Boolean =
    try isStartingProcessAlive()
    catch case _: NoSuchFileException => false

  // `infra/app-sdk/dev.sh` writes its process id and then becomes the CLI.
  private def isStartingProcessAlive(): Boolean =
    val starting = for
      pid <- Files.readString(startingFile).trim.toLongOption
      process <- ProcessHandle.of(pid).toScala
      startedAt <- process.info.startInstant.toScala
      writtenAt = Files.getLastModifiedTime(startingFile).toInstant
      // A process that started after the file was written reuses the id.
      if process.isAlive && startedAt.isBefore(writtenAt.plus(ClockTolerance))
    yield process
    starting.isDefined

  def deleteStartingMark(): Unit =
    val _ = Files.deleteIfExists(startingFile)

  def readState(): Option[DevState] =
    try workspace.read(stateFile).flatMap(text => decode[DevState](text).toOption)
    catch case _: NoSuchFileException => None

  def writeState(state: DevState): Unit = workspace.write(stateFile, state.asJson.noSpaces)

  def deleteState(): Unit =
    val _ = Files.deleteIfExists(workspace.resolve(stateFile))

  /** What the running app says, as [[DevTranslations]] left it. */
  def readAppCopy(): Either[I18nFailure, AppCopy] =
    workspace
      .read(appCopyFile)
      .toRight(I18nFailure.AppArtifactUnreadable(appCopyFile, "is not a file"))
      .flatMap(AppCopyReader.decode(appCopyFile, _))

  def writeAppCopy(copy: AppCopy): Unit =
    workspace.write(appCopyFile, AppCopy.encode(copy).noSpaces)

  def deleteAppCopy(): Unit =
    val _ = Files.deleteIfExists(workspace.resolve(appCopyFile))

  /** Keeps one secret, so a restart signs nobody out. */
  def createAuthSecret(): Unit =
    if !Files.exists(authSecret) then
      val secret = new Array[Byte](32)
      SecureRandom().nextBytes(secret)
      val _ = Files.write(authSecret, secret)

  /** Remembers the app's process, for a run after one that was killed. */
  def recordApp(app: ProcessHandle): Unit =
    val _ = Files.writeString(processFile, RecordedProcess.of(app).asJson.noSpaces)

  /** The app that an earlier, killed `marcel dev` left running. */
  def leftoverApp(): Option[ProcessHandle] =
    for
      text <- Option.when(Files.exists(processFile))(Files.readString(processFile))
      recorded <- decode[RecordedProcess](text).toOption
      app <- ProcessHandle.of(recorded.pid).toScala
      if RecordedProcess.of(app) == recorded
    yield app

  def hasDevAccount: Boolean = Files.exists(accountMarker)

  def recordDevAccount(): Unit =
    val _ = Files.write(accountMarker, Array.emptyByteArray)

object DevDirectory:
  val Location = "data/dev"

  // Systems reuse process ids, so the start time tells the app from another.
  private final case class RecordedProcess(pid: Long, startedAt: Option[Instant])
      derives Codec.AsObject

  private object RecordedProcess:
    def of(process: ProcessHandle): RecordedProcess =
      RecordedProcess(process.pid, process.info.startInstant.toScala)

  private val ClockTolerance = Duration.ofSeconds(5)
  private val LockAttempts = 5
  private val LockRetryMillis = 100L
