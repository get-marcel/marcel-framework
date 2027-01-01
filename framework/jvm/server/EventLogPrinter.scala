package marcel.server

import marcel.runtime.store.EventStoreFormat

import java.io.{
  BufferedWriter,
  FileDescriptor,
  FileOutputStream,
  IOException,
  OutputStream,
  OutputStreamWriter
}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.sql.{DriverManager, SQLException}
import scala.util.Using

/** Prints the events of an app's database file as JSON, one per line, oldest first: what a segment
  * of its S3 log holds. It changes nothing, and the app may be running. In an app's image:
  * `java -cp /opt/marcel/app.jar marcel.server.EventLogPrinter /data/app.db`.
  */
object EventLogPrinter:
  enum Failure:
    case NoFile(path: Path)
    case Unreadable(path: Path, error: Exception)
    case OutputStopped(error: IOException)

    override def toString: String = this match
      case NoFile(path) => s"There is no database at $path."
      case Unreadable(path, error) => s"Could not read the events in $path: ${error.getMessage}"
      case OutputStopped(error) => s"Not all events were written: ${error.getMessage}"

  def main(args: Array[String]): Unit = args.toList match
    case List(path) =>
      printToStandardOutput(Path.of(path)).left.foreach { failure =>
        System.err.println(failure)
        sys.exit(1)
      }
    case _ =>
      System.err.println("usage: EventLogPrinter <database file>")
      sys.exit(2)

  def printToStandardOutput(path: Path): Either[Failure, Unit] =
    // System.out would hide a failed write.
    print(path, FileOutputStream(FileDescriptor.out))

  /** Writes UTF-8 to `out`, which stays open. */
  def print(path: Path, out: OutputStream): Either[Failure, Unit] =
    // SQLite would make an empty file.
    if !Files.isRegularFile(path) then Left(Failure.NoFile(path))
    else
      try
        val lines = BufferedWriter(OutputStreamWriter(out, UTF_8))
        Using.resource(DriverManager.getConnection(s"jdbc:sqlite:$path")) { connection =>
          Using.resource(connection.createStatement()) { statement =>
            statement.execute("PRAGMA busy_timeout=5000"): Unit
            statement.execute("PRAGMA query_only=ON"): Unit
          }
          // A damaged block must not hide the events before it.
          try
            EventStoreFormat.eventLines(connection)(_.foreach { line =>
              lines.write(line)
              lines.write('\n')
            })
          finally lines.flush()
        }
        Right(())
      catch
        case error: IOException => Left(Failure.OutputStopped(error))
        case error: (SQLException | IllegalStateException) =>
          Left(Failure.Unreadable(path, error))
