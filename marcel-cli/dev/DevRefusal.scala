package marcel.cli.dev

import marcel.cli.workspace.WorkspaceLayout

import java.nio.file.Path

/** Why `marcel dev` did not start. */
enum DevRefusal:
  case NotPrepared
  case NotAnApp(folder: Path)
  case AlreadyRunning(url: Option[String])
  case PortInUse(port: Int)

  /** Differs from every exit code of `marcel dev status`. */
  def exitCode: Int = this match
    case NotPrepared | NotAnApp(_) => 1
    case AlreadyRunning(_) => 5
    case PortInUse(_) => 6

  override def toString: String = this match
    case NotPrepared => "Run this command as marcel dev, which prepares the app for it."
    case NotAnApp(folder) =>
      s"$folder is not a Marcel app: it has no ${WorkspaceLayout.ProjectFile}"
    case AlreadyRunning(url) =>
      val address = url.fold("")(known => s" at $known")
      s"This app is already running$address. `marcel dev status` says how it is."
    case PortInUse(port) =>
      s"Port $port is in use. Choose another one, for example: marcel dev --port ${port + 1}"
