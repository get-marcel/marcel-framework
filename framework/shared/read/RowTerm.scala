package marcel.read

import kyo.{Chunk, Sql}

import scala.NamedTuple
import scala.annotation.targetName
import scala.compiletime.error
import scala.language.implicitConversions

/** A condition on one row, written over its stored fields: `_.status == Status.Open`. */
type RowFilter[Row] = RowColumns[Row] => RowTerm[Row, Boolean]

object RowFilter:
  private[marcel] def term[Row](filter: RowFilter[Row]): RowTerm[Row, Boolean] =
    filter(RowColumns[Row]())

/** The fields of the case class `Row`, each as a [[RowTerm]] of its type. */
final class RowColumns[Row] private[read] extends Selectable:
  type Fields = NamedTuple.Map[NamedTuple.From[Row], [V] =>> RowTerm[Row, V]]

  def selectDynamic(name: String): RowTerm[Row, Any] =
    // Every row has the same fields, so the first one read gives the index.
    var index = -1
    RowTerm(
      row =>
        if index < 0 then index = productOf(row).productElementNames.indexOf(name)
        productOf(row).productElement(index)
      ,
      Sql.Column[name.type, Any](RowColumns.alias, name, name)
    )

  private def productOf(row: Row): Product = row.asInstanceOf[Product]

object RowColumns:
  private[marcel] val alias = "row"

/** A value computed from the stored fields of a `Row`: a column of the kyo-sql query, and the same
  * value read from a row in memory. Every operation defined here means the same in both, and any
  * other one does not compile. A condition is always true or false: an absent field equals no
  * value, so `!(_.ownerId.contains(id))` keeps the rows without an owner.
  */
final class RowTerm[Row, V] private[read] (
    private[marcel] val valueIn: Row => V,
    private[marcel] val sql: Sql.Term[V]
):
  private[marcel] def apply(row: Row): V = valueIn(row)

  @targetName("isEqualTo")
  def ==[Other](other: Other)(using equality: RowEquality[V, Other]): RowTerm[Row, Boolean] =
    RowTerm(row => (valueIn(row): Any) == other, equality.sql(sql, other))

  @targetName("isDifferentFrom")
  def !=[Other](other: Other)(using RowEquality[V, Other]): RowTerm[Row, Boolean] =
    !(this == other)

object RowTerm:
  private type Condition[Row] = RowTerm[Row, Boolean]

  /** Turns a plain Boolean, which a query would not see, into a compile error. */
  implicit inline def refusePlainBoolean[Row](test: Boolean): RowTerm[Row, Boolean] =
    error(
      "This test is a plain Boolean, so it cannot run in the database. Start each comparison with " +
        "a field of the row: `_.ownerId == id`, not `id == _.ownerId`; `_.id.in(ids)`, not " +
        "`ids.contains(_.id)`. Decide what does not read the row outside the filter. For any " +
        "other test, filter in memory with `.all.filter(...)`; in a read rule, write " +
        "`ReadPredicate.auth((row, _) => ...)`."
    )

  extension [Row](left: Condition[Row])
    def &&(right: Condition[Row]): Condition[Row] = RowTerm(
      row => left.valueIn(row) && right.valueIn(row),
      Sql.Logical(left.sql, Sql.Logical.Op.And, right.sql)
    )
    def ||(right: Condition[Row]): Condition[Row] = RowTerm(
      row => left.valueIn(row) || right.valueIn(row),
      Sql.Logical(left.sql, Sql.Logical.Op.Or, right.sql)
    )
    def unary_! : Condition[Row] = RowTerm(row => !left.valueIn(row), Sql.Not(left.sql))

  extension [Row, V](term: RowTerm[Row, V])
    /** Whether the field equals one of `values`. */
    def in(values: Iterable[V])(using form: StoredForm[V]): Condition[Row] =
      val searched = values.toSet[V]
      val scalars = searched.toList.flatMap(form.scalar).map(_.term)
      RowTerm(
        row => searched.contains(term.valueIn(row)),
        if scalars.isEmpty then constantSql(false)
        else Sql.InValues(sameColumn[StoredScalar](term.sql), Chunk.from(scalars))
      )

    def <(bound: V)(using NumberForm[V]): Condition[Row] =
      ordered(term, Sql.Comparison.Op.Lt, bound)
    def <=(bound: V)(using NumberForm[V]): Condition[Row] =
      ordered(term, Sql.Comparison.Op.Lte, bound)
    def >(bound: V)(using NumberForm[V]): Condition[Row] =
      ordered(term, Sql.Comparison.Op.Gt, bound)
    def >=(bound: V)(using NumberForm[V]): Condition[Row] =
      ordered(term, Sql.Comparison.Op.Gte, bound)

    def isBefore(bound: V)(using TimeForm[V]): Condition[Row] =
      ordered(term, Sql.Comparison.Op.Lt, bound)
    def isAfter(bound: V)(using TimeForm[V]): Condition[Row] =
      ordered(term, Sql.Comparison.Op.Gt, bound)

  extension [Row, V, Raw](term: RowTerm[Row, V])(using form: PrimitiveForm[V, Raw])
    def value: RowTerm[Row, Raw] = converted(term, form.unwrap)

  extension [Row, V](term: RowTerm[Row, V])(using form: DurationForm[V])
    def millis: RowTerm[Row, Long] = converted(term, form.millis)

  /** Text operations tell case and accents apart, as Scala does. */
  extension [Row](term: RowTerm[Row, String])
    def startsWith(prefix: String): Condition[Row] =
      RowTerm(
        row => term.valueIn(row).startsWith(prefix),
        searchSql(prefix)(searched =>
          equalSql(call("instr", term.sql, searched), Some(StoredScalar.Integer(1)))
        )
      )
    def endsWith(suffix: String): Condition[Row] =
      val start = StoredScalar.Integer(-suffix.codePointCount(0, suffix.length).toLong).term
      RowTerm(
        row => term.valueIn(row).endsWith(suffix),
        searchSql(suffix)(
          Sql.Comparison(call("substr", term.sql, start), Sql.Comparison.Op.Eq, _)
        )
      )
    @targetName("containsText")
    def contains(part: String): Condition[Row] =
      RowTerm(
        row => term.valueIn(row).contains(part),
        searchSql(part)(searched =>
          Sql.Comparison(
            call("instr", term.sql, searched),
            Sql.Comparison.Op.Gt,
            StoredScalar.Integer(0).term
          )
        )
      )
    @targetName("isEmptyText")
    def isEmpty: Condition[Row] = term == ""
    @targetName("nonEmptyText")
    def nonEmpty: Condition[Row] = term != ""

  extension [Row, V](term: RowTerm[Row, Option[V]])
    def isEmpty: Condition[Row] = RowTerm(term.valueIn(_).isEmpty, Sql.IsAbsent(term.sql))
    def isDefined: Condition[Row] = RowTerm(term.valueIn(_).isDefined, Sql.IsPresent(term.sql))
    def nonEmpty: Condition[Row] = isDefined
    def contains(value: V)(using RowEquality[V, V]): Condition[Row] = exists(_ == value)

    /** Whether the field is present and its value satisfies `test`. */
    def exists(test: RowTerm[Row, V] => Condition[Row]): Condition[Row] =
      isDefined && test(present(term))

    /** Whether the field is absent or its value satisfies `test`. */
    def forall(test: RowTerm[Row, V] => Condition[Row]): Condition[Row] =
      isEmpty || test(present(term))

  private def ordered[Row, V](
      term: RowTerm[Row, V],
      operator: Sql.Comparison.Op,
      bound: V
  )(using form: OrderedForm[V]): Condition[Row] =
    val isMet: (V, V) => Boolean = operator match
      case Sql.Comparison.Op.Lt => form.ordering.lt
      case Sql.Comparison.Op.Lte => form.ordering.lteq
      case Sql.Comparison.Op.Gt => form.ordering.gt
      case Sql.Comparison.Op.Gte => form.ordering.gteq
      case Sql.Comparison.Op.Eq => form.ordering.equiv
      case Sql.Comparison.Op.NotEq => !form.ordering.equiv(_, _)
    RowTerm(
      row => isMet(term.valueIn(row), bound),
      orderedSql(term.sql, operator, form.bound(bound))
    )

  private def orderedSql(
      column: Sql.Term[?],
      operator: Sql.Comparison.Op,
      bound: Bound
  ): Sql.Term[Boolean] =
    val isBelow = operator == Sql.Comparison.Op.Lt || operator == Sql.Comparison.Op.Lte
    bound match
      case Bound.At(scalar) => Sql.Comparison(column, operator, scalar.term)
      case Bound.JustAbove(scalar) =>
        val nearest = if isBelow then Sql.Comparison.Op.Lte else Sql.Comparison.Op.Gt
        Sql.Comparison(column, nearest, scalar.term)
      case Bound.AboveAll => constantSql(isBelow)
      case Bound.BelowAll => constantSql(!isBelow)
      case Bound.Unordered => constantSql(false)

  private[read] def equalSql(
      column: Sql.Term[?],
      scalar: Option[StoredScalar]
  ): Sql.Term[Boolean] =
    scalar.fold(constantSql(false))(value =>
      Sql.Comparison(column, Sql.Comparison.Op.Eq, value.term)
    )

  // The guard keeps a condition on an absent field false, where SQL alone gives NULL.
  private[read] def presentSql(
      column: Sql.Term[?],
      condition: Sql.Term[Boolean]
  ): Sql.Term[Boolean] =
    Sql.Logical(Sql.IsPresent(column), Sql.Logical.Op.And, condition)

  private def constantSql(isTrue: Boolean): Sql.Term[Boolean] =
    val one = StoredScalar.Integer(1)
    Sql.Comparison(
      one.term,
      if isTrue then Sql.Comparison.Op.Eq else Sql.Comparison.Op.NotEq,
      one.term
    )

  private def converted[Row, V, Raw](
      term: RowTerm[Row, V],
      convert: V => Raw
  ): RowTerm[Row, Raw] =
    RowTerm(row => convert(term.valueIn(row)), sameColumn(term.sql))

  // Only for a field already known to be present.
  private def present[Row, V](term: RowTerm[Row, Option[V]]): RowTerm[Row, V] =
    RowTerm(row => term.valueIn(row).get, sameColumn(term.sql))

  private def sameColumn[Stored](column: Sql.Term[?]): Sql.Term[Stored] =
    column.asInstanceOf[Sql.Term[Stored]]

  // LIKE ignores the case of ASCII letters; instr and substr do not.
  private def call(name: String, arguments: Sql.Term[?]*): Sql.Term[StoredScalar] =
    Sql.FunctionCall(name, Chunk.from(arguments))

  private def searchSql(text: String)(
      search: Sql.Term[StoredScalar] => Sql.Term[Boolean]
  ): Sql.Term[Boolean] =
    if text.isEmpty then constantSql(true) else search(StoredScalar.Text(text).term)
