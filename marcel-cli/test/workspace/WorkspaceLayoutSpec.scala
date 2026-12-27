package marcel.cli.workspace

import marcel.i18n.Locale
import munit.FunSuite

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.util.concurrent.atomic.AtomicBoolean

class WorkspaceLayoutSpec extends FunSuite:

  private def freshWorkspace(): WorkspaceLayout =
    WorkspaceLayout(Files.createTempDirectory("marcel-workspace-layout"))

  test("the root is absolute and normalized") {
    assertEquals(WorkspaceLayout(Path.of("/work/app/../app")).root, Path.of("/work/app"))
    assertEquals(
      WorkspaceLayout(Path.of("app/../app")).root,
      Path.of("app").toAbsolutePath
    )
  }

  test("each workspace file sits at its own relative path") {
    val workspace = WorkspaceLayout(Path.of("/work/app"))
    assertEquals(workspace.appContract, Path.of("/work/app/.studio/app-contract.json"))
    assertEquals(
      workspace.structuredRequirements,
      Path.of("/work/app/.studio/structured-requirements.json")
    )
    assertEquals(workspace.breakerManifest, Path.of("/work/app/.studio/breaker-manifest.json"))
    assertEquals(workspace.sourceRoot(SourceRoot.TestJs), Path.of("/work/app/test-js"))
    assertEquals(workspace.compileOutputs, Path.of("/work/app/.scala-build/marcel-contract"))
  }

  test("AppContract reads fall back only when canonical files are absent") {
    val workspace = freshWorkspace()
    workspace.write(WorkspaceLayout.LegacyAppContractFile, "legacy")
    workspace.write(WorkspaceLayout.legacyAppContractTranslationFile(Locale.PtBr), "legacy-i18n")

    assertEquals(
      workspace.appContractForRead,
      workspace.resolve(WorkspaceLayout.LegacyAppContractFile)
    )
    assertEquals(
      workspace.appContractTranslationFileForRead(Locale.PtBr),
      WorkspaceLayout.legacyAppContractTranslationFile(Locale.PtBr)
    )

    workspace.write(WorkspaceLayout.AppContractFile, "canonical")
    workspace.write(WorkspaceLayout.appContractTranslationFile(Locale.PtBr), "canonical-i18n")

    assertEquals(workspace.appContractForRead, workspace.appContract)
    assertEquals(
      workspace.appContractTranslationFileForRead(Locale.PtBr),
      WorkspaceLayout.appContractTranslationFile(Locale.PtBr)
    )
  }

  test("a written file has the permissions of any new file") {
    val workspace = freshWorkspace()
    workspace.write("web/i18n/pt-BR.json", "{}")
    val ordinary = Files.createFile(workspace.resolve("web/i18n/ordinary.json"))
    assertEquals(
      Files.getPosixFilePermissions(workspace.resolve("web/i18n/pt-BR.json")),
      Files.getPosixFilePermissions(ordinary)
    )
  }

  test("a file's relative path joins its segments with a slash") {
    val workspace = WorkspaceLayout(Path.of("/work/app"))
    assertEquals(
      workspace.relativePath(Path.of("/work/app/jvm/services/OrderService.scala")),
      "jvm/services/OrderService.scala"
    )
  }

  test("an absent file reads as None and a written one reads back") {
    val workspace = freshWorkspace()
    assertEquals(workspace.read("shared/Notes.scala"), None)
    workspace.write("shared/Notes.scala", "package app\n")
    assertEquals(workspace.read("shared/Notes.scala"), Some("package app\n"))
    workspace.write("shared/Notes.scala", "package app.notes\n")
    assertEquals(workspace.read("shared/Notes.scala"), Some("package app.notes\n"))
    assertEquals(
      WorkspaceLayout.filesUnder(workspace.resolve("shared")).map(workspace.relativePath),
      List("shared/Notes.scala")
    )
  }

  test("a directory reads as no file") {
    val workspace = freshWorkspace()
    Files.createDirectories(workspace.resolve("shared/Notes.scala"))
    assertEquals(workspace.read("shared/Notes.scala"), None)
  }

  test("files under a directory are the regular files at any depth, sorted by path") {
    val workspace = freshWorkspace()
    List("jvm/b/Two.scala", "jvm/One.scala", "jvm/a/notes.txt").foreach(relative =>
      workspace.write(relative, "")
    )
    Files.createDirectories(workspace.resolve("jvm/empty"))
    assertEquals(
      WorkspaceLayout.filesUnder(workspace.sourceRoot(SourceRoot.Jvm)).map(workspace.relativePath),
      List("jvm/One.scala", "jvm/a/notes.txt", "jvm/b/Two.scala")
    )
  }

  test("files that come and go during the listing never make it fail") {
    val workspace = freshWorkspace()
    workspace.write("jvm/One.scala", "")
    val directory = workspace.sourceRoot(SourceRoot.Jvm)
    val isListing = AtomicBoolean(true)
    val editor = Thread.ofPlatform().start { () =>
      while isListing.get do
        (1 to 20).foreach(number =>
          val _ = Files.createDirectories(directory.resolve(s"temporary-$number/nested"))
        )
        (1 to 20).foreach { number =>
          Files.deleteIfExists(directory.resolve(s"temporary-$number/nested"))
          Files.deleteIfExists(directory.resolve(s"temporary-$number"))
        }
    }
    try
      (1 to 3000).foreach(_ =>
        assertEquals(
          WorkspaceLayout.filesUnder(directory).map(workspace.relativePath),
          List("jvm/One.scala")
        )
      )
    finally
      isListing.set(false)
      editor.join()
  }

  test("an app is a folder with a project file") {
    val workspace = freshWorkspace()
    assert(!workspace.hasProject)
    workspace.write("project.scala", "")
    assert(workspace.hasProject)
  }

  test("a relative path starts below its directory") {
    assertEquals(
      WorkspaceLayout.relativePath(Path.of("/app/web"), Path.of("/app/web/img/logo.svg")),
      "img/logo.svg"
    )
  }

  test("an absent directory has no files") {
    assertEquals(WorkspaceLayout.filesUnder(freshWorkspace().resolve("missing")), Nil)
  }

  test("a source root's Scala sources leave other files out") {
    val workspace = freshWorkspace()
    Files.writeString(
      Files.createDirectories(workspace.resolve("shared")).resolve("README.md"),
      "",
      StandardCharsets.UTF_8
    )
    workspace.write("shared/Entities.scala", "")
    assertEquals(
      workspace.scalaSources(SourceRoot.Shared).map(workspace.relativePath),
      List("shared/Entities.scala")
    )
  }

  test("a Scala source is a file named .scala") {
    assert(WorkspaceLayout.isScalaSource(Path.of("shared/Entities.scala")))
    assert(!WorkspaceLayout.isScalaSource(Path.of("shared/scala/README.md")))
  }

  test("the per-locale files are named for the locale's tag") {
    assertEquals(
      WorkspaceLayout.appContractTranslationFile(Locale.PtBr),
      ".studio/app-contract.pt-BR.json"
    )
    assertEquals(WorkspaceLayout.appCatalogFile(Locale.En), "web/i18n/en.json")
  }

  test("a web file sits under the web directory") {
    assertEquals(WorkspaceLayout.webFile("login.html"), "web/login.html")
  }
