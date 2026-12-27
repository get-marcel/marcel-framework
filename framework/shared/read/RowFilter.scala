package marcel.read

import marcel.macros.RowFilterMacro

import scala.annotation.publicInBinary

/** A row test that runs in memory, with the same test as a [[RowCondition]] a database can run. */
final class RowFilter[A] private (
    test: A => Boolean,
    conditionOf: () => RowCondition
) extends (A => Boolean):
  def apply(row: A): Boolean = test(row)

  /** The database form. Each call evaluates again the values the test compares with, so a query
    * calls it once.
    */
  def condition: RowCondition = conditionOf()

object RowFilter:

  /** Both forms of `test`, a lambda that compares stored fields with values:
    *
    *   - `==` and `!=` on any field stored as one value, and a Boolean field by itself;
    *   - `<`, `<=`, `>` and `>=` on numbers, `isBefore` and `isAfter` on instants and dates;
    *   - `isEmpty`, `isDefined`, `nonEmpty`, `contains`, `exists` and `forall` on optional fields;
    *   - `values.contains(_.field)`, for a `Set`, `Seq` or `Option` but not a range or a sorted
    *     set;
    *   - `&&`, `||` and `!` over these, and any Boolean that does not read the row.
    *
    * A framework primitive also compares through `.value`, and a duration through `.millis`.
    * Anything else is a compile error. A range or a sorted set that its static type hides fails
    * when [[RowFilter.condition]] is built.
    */
  inline def of[A](inline test: A => Boolean): RowFilter[A] =
    ${ RowFilterMacro.filterImpl[A]('test) }

  @publicInBinary private[marcel] def paired[A](
      test: A => Boolean,
      condition: () => RowCondition
  ): RowFilter[A] = new RowFilter(test, condition)
