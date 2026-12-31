package marcel.cli.dev

import cats.data.NonEmptyList
import marcel.cli.i18n.I18nFailure
import marcel.cli.report.{Diagnostic, I18nCode}
import marcel.cli.workspace.WorkspaceLayout
import munit.FunSuite

import java.io.File
import java.nio.channels.FileChannel
import java.nio.file.attribute.FileTime
import java.nio.file.{Files, Path, StandardOpenOption}
import java.time.Instant

class DevDirectorySpec extends FunSuite:

  private def directory() =
    DevDirectory(WorkspaceLayout(Files.createTempDirectory("marcel-dev-directory")))

  test("only one run holds an app, and releasing it lets another in") {
    val dev = directory()
    assert(!dev.isRunning)
    val held = dev.lock().getOrElse(fail("the first run must get the lock"))
    assert(dev.isRunning)
    assertEquals(dev.lock(), None)
    held.channel().close()
    assert(!dev.isRunning)
    dev.lock().foreach(_.channel().close())
  }

  test("another process that only looks at the lock is not a run") {
    val dev = directory()
    dev.lock().foreach(_.channel().close())
    val classpath =
      List(classOf[SharedLockHolder.type], classOf[Option[?]], classOf[CanEqual[?, ?]])
        .map(loaded => Path.of(loaded.getProtectionDomain.getCodeSource.getLocation.toURI))
    val looking = ProcessBuilder(
      "java",
      "-cp",
      classpath.mkString(File.pathSeparator),
      "marcel.cli.dev.SharedLockHolder",
      dev.root.resolve("lock").toString
    ).redirectError(ProcessBuilder.Redirect.INHERIT).start()
    try
      assertEquals(looking.inputReader().readLine(), "held")
      assert(!dev.isRunning)
    finally
      val _ = looking.destroyForcibly().waitFor()
  }

  test("a run is starting while the process that announced it lives") {
    val dev = directory()
    dev.lock().foreach(_.channel().close())
    assert(!dev.isStarting)
    val script = ProcessBuilder("sleep", "60").start()
    try
      val announcement = dev.root.resolve("starting-pid")
      Files.writeString(announcement, s"${script.pid}\n")
      assert(dev.isStarting)
      Files.setLastModifiedTime(announcement, FileTime.from(Instant.now().minusSeconds(60)))
      assert(!dev.isStarting, "a later process with the same id is another one")
      Files.writeString(announcement, s"${script.pid}\n")
      dev.deleteStartingMark()
      assert(!dev.isStarting, "a run that holds the app is no longer starting")
      Files.writeString(announcement, s"${script.pid}\n")
      val _ = script.destroyForcibly().waitFor()
      assert(!dev.isStarting)
    finally
      val _ = script.destroyForcibly()
  }

  test("the state reads back as written, and is gone once deleted") {
    val dev = directory()
    assertEquals(dev.readState(), None)
    List(
      DevOutcome.Building,
      DevOutcome.Ready(TranslationProblems.TextsUnreadable("boom")),
      DevOutcome.Ready(
        TranslationProblems.Findings(
          List(Diagnostic(I18nCode.I18nPending, "web/i18n/pt-BR.json", "'Book'", Some("Write it.")))
        )
      ),
      DevOutcome.Failed(NonEmptyList.one(DevProblem(DevStep.CompileServer, "[error] no")))
    ).foreach { outcome =>
      val sources = Fingerprint.of(Nil)
      val state =
        DevState("http://localhost:8080/", "/app/data/dev/app.log", sources, Some(sources), outcome)
      dev.writeState(state)
      assertEquals(dev.readState(), Some(state))
    }
    dev.deleteState()
    assertEquals(dev.readState(), None)
  }

  test("texts that are absent and texts that do not decode are different failures") {
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-dev-directory"))
    val dev = DevDirectory(workspace)
    val path = "data/dev/build/app-copy.json"
    assertEquals(
      dev.readAppCopy().left.toOption,
      Some(I18nFailure.AppArtifactUnreadable(path, "is not a file"))
    )
    workspace.write(path, "{}")
    dev.readAppCopy() match
      case Left(I18nFailure.UnexpectedShape(source, _)) => assertEquals(source, path)
      case other => fail(s"expected an unexpected shape, got $other")
  }

  test("the auth secret survives a restart") {
    val dev = directory()
    dev.lock().foreach(_.channel().close())
    dev.createAuthSecret()
    val secret = Files.readAllBytes(dev.authSecret).toList
    assertEquals(secret.size, 32)
    dev.createAuthSecret()
    assertEquals(Files.readAllBytes(dev.authSecret).toList, secret)
  }

  test("a leftover app is found while it runs, and never mistaken for another process") {
    val dev = directory()
    dev.lock().foreach(_.channel().close())
    assertEquals(dev.leftoverApp(), None)
    val app = ProcessBuilder("sleep", "60").start()
    try
      dev.recordApp(app.toHandle)
      assertEquals(dev.leftoverApp(), Some(app.toHandle))
      val record = dev.root.resolve("app-process.json")
      val reused =
        Files.readString(record).replaceAll("\"startedAt\":\"\\d+", "\"startedAt\":\"1999")
      Files.writeString(record, reused)
      assertEquals(dev.leftoverApp(), None)
      dev.recordApp(app.toHandle)
      AppProcess.stop(app.toHandle)
      assertEquals(dev.leftoverApp(), None)
    finally
      val _ = app.destroyForcibly()
  }

  test("the development account is remembered") {
    val dev = directory()
    dev.lock().foreach(_.channel().close())
    assert(!dev.hasDevAccount)
    dev.recordDevAccount()
    assert(dev.hasDevAccount)
  }

object SharedLockHolder:
  def main(args: Array[String]): Unit =
    val channel = FileChannel.open(Path.of(args(0)), StandardOpenOption.READ)
    val held = channel.lock(0L, Long.MaxValue, true)
    println("held")
    Thread.sleep(60000L)
    held.close()
