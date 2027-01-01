package marcel.server

import marcel.runtime.store.EventStoreFormat

import java.io.PrintStream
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

    override def toString: String = this match
      case NoFile(path) => s"There is no database at $path."
      case Unreadable(path, error) => s"Could not read the events in $path: ${error.getMessage}"

  def main(args: Array[String]): Unit = args.toList match
    case List(path) =>
      print(Path.of(path), System.out).left.foreach { failure =>
        System.err.println(failure)
        sys.exit(1)
      }
    case _ =>
      System.err.println("usage: EventLogPrinter <database file>")
      sys.exit(2)

  def print(path: Path, out: PrintStream): Either[Failure, Unit] =
    // SQLite would make an empty file.
    if !Files.isRegularFile(path) then Left(Failure.NoFile(path))
    else
      try
        Using.resource(DriverManager.getConnection(s"jdbc:sqlite:$path")) { connection =>
          Using.resource(connection.createStatement()) { statement =>
            statement.execute("PRAGMA busy_timeout=5000"): Unit
            statement.execute("PRAGMA query_only=ON"): Unit
          }
          // checkError is true once `| head` has read enough.
          EventStoreFormat.eventLines(connection)(
            _.takeWhile(_ => !out.checkError()).foreach(out.println)
          )
        }
        Right(())
      catch
        case error: (SQLException | IllegalStateException) =>
          Left(Failure.Unreadable(path, error))
