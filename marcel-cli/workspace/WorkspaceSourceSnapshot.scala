package marcel.cli.workspace

import java.nio.charset.StandardCharsets
import java.nio.file.Files

final case class MarkedLine(line: Int, marker: ObligationMarker)

/** One Scala source; `path` is workspace-relative with `/` separators. */
final case class WorkspaceSourceFile(root: SourceRoot, path: String, text: String):
  lazy val markedLines: List[MarkedLine] =
    text.linesIterator.zipWithIndex
      .flatMap((line, index) => ObligationMarker.parse(line).map(MarkedLine(index + 1, _)))
      .toList

final case class WorkspaceSourceSnapshot(files: List[WorkspaceSourceFile]):
  private lazy val markers: Set[ObligationMarker] =
    files.flatMap(_.markedLines.map(_.marker)).toSet

  def hasMarker(marker: ObligationMarker): Boolean = markers(marker)

  def in(roots: Set[SourceRoot]): List[WorkspaceSourceFile] =
    files.filter(file => roots(file.root))

object WorkspaceSourceSnapshot:
  def read(workspace: WorkspaceLayout): WorkspaceSourceSnapshot =
    WorkspaceSourceSnapshot(SourceRoot.values.toList.flatMap { root =>
      workspace
        .scalaSources(root)
        .map(path =>
          WorkspaceSourceFile(
            root,
            workspace.relativePath(path),
            Files.readString(path, StandardCharsets.UTF_8)
          )
        )
    })
