package marcel.read

import marcel.macros.RowFilterMacro

/** A row test that runs in memory, with the same test as a [[RowCondition]] a database can run.
  * `condition` evaluates the values the test compares with, on first use.
  */
final class RowFilter[A](val matches: A => Boolean, conditionOf: () => RowCondition):
  lazy val condition: RowCondition = conditionOf()

object RowFilter:

  /** Both forms of `test`, a lambda that compares stored fields with values:
    *
    *   - `==` and `!=` on any field stored as one value, and a Boolean field by itself;
    *   - `<`, `<=`, `>` and `>=` on numbers, `isBefore` and `isAfter` on instants and dates;
    *   - `isEmpty`, `isDefined`, `nonEmpty`, `contains`, `exists` and `forall` on optional fields;
    *   - `values.contains(_.field)`;
    *   - `&&`, `||` and `!` over these, and any Boolean that does not read the row.
    *
    * A framework primitive also compares through `.value`. Anything else is a compile error.
    */
  inline def of[A](inline test: A => Boolean): RowFilter[A] =
    ${ RowFilterMacro.filterImpl[A]('test) }
