package marcel.cli.dev

import marcel.cli.compile.ScalaCliCompiler
import marcel.cli.workspace.WorkspaceLayout

import java.nio.file.{Files, NoSuchFileException, Path, StandardCopyOption}

/** The files the development app serves: the app's `web/` plus the built page. */
object WebDirectory:

  /** Makes `served` hold `sources` and `built` (served name to file) and nothing else, except the
    * state file. A source removed during the call is left out.
    */
  def sync(sources: Path, built: Map[String, Path], served: Path): Unit =
    val authored = WorkspaceLayout
      .filesUnder(sources)
      .map(file => WorkspaceLayout.relativePath(sources, file) -> file)
      .filterNot((path, _) => SourceSnapshot.GeneratedWebFiles.contains(s"web/$path"))
      .toMap
    val wanted = authored.keySet ++ built.keySet
    WorkspaceLayout
      .filesUnder(served)
      .map(WorkspaceLayout.relativePath(served, _))
      .filterNot(path => wanted.contains(path) || path == ReloadScript.StatePath)
      .foreach(path => Files.deleteIfExists(served.resolve(path)))
    (authored -- built.keySet).foreach { (path, file) =>
      try copyIfChanged(file, served.resolve(path))
      catch case _: NoSuchFileException => ()
    }
    built.foreach((path, file) => copyIfChanged(file, served.resolve(path)))

  private def copyIfChanged(file: Path, target: Path): Unit =
    // Only stale folders: `sync` has deleted the files that were in it.
    if Files.isDirectory(target) then ScalaCliCompiler.cleanupBestEffort(target)
    if !Files.exists(target) || Files.mismatch(file, target) != -1 then
      val _ = Files.createDirectories(target.getParent)
      val _ = Files.copy(file, target, StandardCopyOption.REPLACE_EXISTING)
