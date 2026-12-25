package marcel.cli.workspace

import marcel.server.FrameworkVersion
import marcel.cli.report.*

import java.io.IOException
import java.nio.file.attribute.BasicFileAttributes
import java.nio.file.{FileVisitResult, Files, Path, SimpleFileVisitor}
import scala.collection.mutable.ListBuffer

/** The framework jar alone says which framework a build contains. */
object ReservedFrameworkResourceCheck:

  val Code = InspectionCode.ReservedFrameworkResource

  private val Reserved = Path.of(FrameworkVersion.ResourcePath)

  private val BuildDirectoryNames =
    Set(".scala-build", ".bsp", ".bloop", ".git", "node_modules")

  def inspect(workspace: WorkspaceLayout): List[Diagnostic] =
    reservedFiles(workspace.root).map { file =>
      val relativePath = workspace.relativePath(file)
      Diagnostic(
        Code,
        relativePath,
        s"$relativePath would shadow ${FrameworkVersion.ResourcePath}, which the framework " +
          "writes into every build to say which framework version it contains",
        hint = Some("Delete the file: an app never ships a resource at that path.")
      )
    }

  private def reservedFiles(root: Path): List[Path] =
    val found = ListBuffer.empty[Path]
    val _ = Files.walkFileTree(
      root,
      new SimpleFileVisitor[Path]:
        override def preVisitDirectory(
            directory: Path,
            attributes: BasicFileAttributes
        ): FileVisitResult =
          if directory != root && BuildDirectoryNames(directory.getFileName.toString) then
            FileVisitResult.SKIP_SUBTREE
          else FileVisitResult.CONTINUE

        override def visitFile(file: Path, attributes: BasicFileAttributes): FileVisitResult =
          if attributes.isRegularFile && file.endsWith(Reserved) then found += file
          FileVisitResult.CONTINUE

        override def visitFileFailed(file: Path, failure: IOException): FileVisitResult =
          FileVisitResult.CONTINUE
    )
    found.toList.sortBy(_.toString)
