package marcel.cli.inspection.tasty

import java.nio.file.Path
import marcel.cli.report.*
import marcel.cli.workspace.*
import scala.quoted.Quotes

private[cli] final class WorkspaceSources(workspace: WorkspaceLayout):

  def relativeFile(sourcePath: String): Option[String] =
    val raw = Path.of(sourcePath)
    val file = (if raw.isAbsolute then raw else workspace.root.resolve(raw)).normalize()
    Option.when(file.startsWith(workspace.root))(workspace.relativePath(file))

  def file(using quotes: Quotes)(position: quotes.reflect.Position): Option[String] =
    relativeFile(position.sourceFile.path)

  def location(using quotes: Quotes)(position: quotes.reflect.Position): Option[SourceLocation] =
    file(position).map(SourceLocation(_, position.startLine + 1))

  /** Like `location`, but None for a synthetic tree without a source span. */
  def spannedLocation(using
      quotes: Quotes
  )(position: quotes.reflect.Position): Option[SourceLocation] =
    if position.start >= 0 then location(position) else None
