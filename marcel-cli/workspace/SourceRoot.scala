package marcel.cli.workspace

import marcel.cli.report.*

/** A workspace source directory, in report order. */
enum SourceRoot(val directory: String):
  case Shared extends SourceRoot("shared")
  case Jvm extends SourceRoot("jvm")
  case Js extends SourceRoot("js")
  case Test extends SourceRoot("test")
  case TestJs extends SourceRoot("test-js")

  def containsFile(relativePath: String): Boolean = relativePath.startsWith(s"$directory/")

  def contains(location: SourceLocation): Boolean = containsFile(location.file)

  /** The workspace-relative prefix of a directory under this root. */
  def subdirectory(name: String): String = s"$directory/$name/"

  /** The workspace-relative path of a file or directory under this root. */
  def path(name: String): String = s"$directory/$name"

object SourceRoot:
  /** The roots one or both app platforms compile; tests live outside them. */
  val application: List[SourceRoot] = List(Shared, Jvm, Js)

  /** `shared/` and `jvm/` declarations win a name over `js/` ones. */
  val namePrecedence: Ordering[SourceLocation] =
    Ordering.by(source => (Js.contains(source), source.file, source.line))
