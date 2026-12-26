package marcel.cli.dev

import marcel.cli.workspace.WorkspaceLayout

import java.nio.file.{Files, NoSuchFileException, Path, StandardCopyOption}

/** The files the development app serves: the app's `web/` plus the built page. */
object WebDirectory:

  /** Makes `served` hold `sources` and `built` (served name to file) and nothing else, except the
    * state file. A source removed during the call is left out.
    */
  def sync(sources: Path, built: Map[String, Path], served: Path): Unit =
    val sourceLayout = WorkspaceLayout(sources)
    val servedLayout = WorkspaceLayout(served)
    val authored = WorkspaceLayout
      .filesUnder(sources)
      .map(file => sourceLayout.relativePath(file) -> file)
      .filterNot((path, _) => SourceSnapshot.GeneratedWebFiles.contains(s"web/$path"))
      .toMap
    val wanted = authored.keySet ++ built.keySet
    WorkspaceLayout
      .filesUnder(served)
      .map(servedLayout.relativePath)
      .filterNot(path => wanted.contains(path) || path == ReloadScript.StatePath)
      .foreach(path => Files.deleteIfExists(servedLayout.resolve(path)))
    (authored -- built.keySet).foreach { (path, file) =>
      try copyIfChanged(file, servedLayout.resolve(path))
      catch case _: NoSuchFileException => ()
    }
    built.foreach((path, file) => copyIfChanged(file, servedLayout.resolve(path)))

  private def copyIfChanged(file: Path, target: Path): Unit =
    if !Files.exists(target) || Files.mismatch(file, target) != -1 then
      val _ = Files.createDirectories(target.getParent)
      val _ = Files.copy(file, target, StandardCopyOption.REPLACE_EXISTING)
