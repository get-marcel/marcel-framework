package marcel.runtime.db

import java.sql.{Connection, PreparedStatement, ResultSet}
import scala.util.Using

private[runtime] type SqlValue = String | Long | Array[Byte]

/** Hands the rows of a query to `read`. They are one object that moves from row to row, so `read`
  * takes what it needs from a row before it asks for the next one.
  */
private[runtime] def select[A](connection: Connection, sql: String, parameters: SqlValue*)(
    read: Iterator[ResultSet] => A
): A =
  Using.resource(connection.prepareStatement(sql)) { statement =>
    bind(statement, parameters)
    Using.resource(statement.executeQuery())(found =>
      read(Iterator.continually(found).takeWhile(_.next()))
    )
  }

private[runtime] def execute(connection: Connection, sql: String): Unit =
  Using.resource(connection.createStatement())(_.execute(sql): Unit)

private[runtime] def execute(statement: PreparedStatement, parameters: SqlValue*): Unit =
  bind(statement, parameters)
  statement.executeUpdate(): Unit

private def bind(statement: PreparedStatement, parameters: Seq[SqlValue]): Unit =
  parameters.zipWithIndex.foreach((value, index) => statement.setObject(index + 1, value))
