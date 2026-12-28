package marcel.read

import io.circe.Json
import kyo.{Chunk, Sql, SqlType}

import scala.NamedTuple
import scala.annotation.targetName
import scala.compiletime.error
import scala.language.implicitConversions

/** A condition on one row, written over its stored fields: `_.status == Status.Open`. */
type RowFilter[Row] = RowColumns[Row] => RowTerm[Row, Boolean]

object RowFilter:
  private[marcel] def condition[Row](filter: RowFilter[Row]): RowCondition[Row] =
    val columns = RowColumns[Row]()
    val term = filter(columns)
    if !columns.areAllReadBy(term) then RowTerm.refuseValueUse()
    RowCondition(term.valueIn, term.sql)

/** A written [[RowFilter]]: the test of a row in memory, and the same test in a kyo-sql query. */
final class RowCondition[Row] private[read] (
    private[marcel] val isMet: Row => Boolean,
    rendered: => Sql.Term[Boolean]
):
  private[marcel] lazy val sql: Sql.Term[Boolean] = rendered
  private[marcel] def apply(row: Row): Boolean = isMet(row)

/** The fields of the case class `Row`, each as a [[RowTerm]] of its type. */
final class RowColumns[Row] private[read] extends Selectable:
  type Fields = NamedTuple.Map[NamedTuple.From[Row], [V] =>> RowTerm[Row, V]]

  // Changes only while its one filter is written.
  private var readCount = 0

  // A read that is missing went to plain Scala code, such as List.contains.
  private[read] def areAllReadBy(term: RowTerm[Row, Boolean]): Boolean =
    term.reads.size == readCount

  def selectDynamic(name: String): RowTerm[Row, Any] =
    readCount += 1
    // Kept from the first row: finding it on each one measured 10 times slower.
    var index = -1
    RowTerm(
      row =>
        if index < 0 then index = productOf(row).productElementNames.indexOf(name)
        productOf(row).productElement(index)
      ,
      Sql.Column[name.type, Any](RowColumns.alias, name, name),
      Set(readCount)
    )

  private def productOf(row: Row): Product = row.asInstanceOf[Product]

object RowColumns:
  private[marcel] val alias = "row"

/** A value computed from the stored fields of a `Row`: a column of the kyo-sql query, and the same
  * value read from a row in memory. Every operation defined here means the same in both. A
  * condition is always true or false: an absent field equals no value, so
  * `!(_.ownerId.contains(id))` keeps the rows without an owner.
  *
  * It is a column, not the value of one: turning it into text, or looking it up in a collection,
  * throws [[UnsupportedOperationException]] when the filter is written.
  */
final class RowTerm[Row, V] private[read] (
    private[read] val valueIn: Row => V,
    rendered: => Sql.Term[V],
    private[read] val reads: Set[Int],
    private[read] val chain: Option[RowTerm.Chain[Row]] = None
):
  private[read] lazy val sql: Sql.Term[V] = rendered

  private def derived[Derived](
      valueOf: Row => Derived,
      derivedSql: => Sql.Term[Derived]
  ): RowTerm[Row, Derived] = RowTerm(valueOf, derivedSql, reads)

  @targetName("isEqualTo")
  def ==[Other](other: Other)(using equality: RowEquality[V, Other]): RowTerm[Row, Boolean] =
    derived(row => (valueIn(row): Any) == other, equality.sql(sql, other))

  @targetName("isDifferentFrom")
  def !=[Other](other: Other)(using RowEquality[V, Other]): RowTerm[Row, Boolean] =
    !(this == other)

  override def toString: String = RowTerm.refuseValueUse()
  override def equals(other: Any): Boolean = RowTerm.refuseValueUse()
  override def hashCode: Int = RowTerm.refuseValueUse()

object RowTerm:
  // Makes `id == _.ownerId`, which would always be false, a compile error.
  given [Row, V]: CanEqual[RowTerm[Row, V], RowTerm[Row, V]] = CanEqual.derived

  private type Condition[Row] = RowTerm[Row, Boolean]

  /** The conditions that one operator joins, however the filter nests them. */
  private[read] final class Chain[Row](
      val operator: Sql.Logical.Op,
      val conditions: Vector[Condition[Row]]
  )

  private def joinedBy[Row](
      operator: Sql.Logical.Op,
      condition: Condition[Row]
  ): Vector[Condition[Row]] =
    condition.chain
      .collect { case chain if chain.operator == operator => chain.conditions }
      .getOrElse(Vector(condition))

  // A tree as deep as the chain is long would overflow the stack of kyo-sql.
  private def balancedSql(
      operator: Sql.Logical.Op,
      terms: Vector[Sql.Term[Boolean]]
  ): Sql.Term[Boolean] = terms match
    case Vector(term) => term
    case _ =>
      val (left, right) = terms.splitAt(terms.size / 2)
      Sql.Logical(balancedSql(operator, left), operator, balancedSql(operator, right))

  private[read] def refuseValueUse(): Nothing = throw UnsupportedOperationException(
    "A filter uses a field as a plain value, but it is a column of the query. Compare the field " +
      "with an operation such as `==` or `in`, or filter in memory with `.all.filter(...)`."
  )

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
    def &&(right: Condition[Row]): Condition[Row] =
      val conditions = joinedBy(Sql.Logical.Op.And, left) ++ joinedBy(Sql.Logical.Op.And, right)
      RowTerm(
        row => conditions.forall(_.valueIn(row)),
        balancedSql(Sql.Logical.Op.And, conditions.map(_.sql)),
        left.reads ++ right.reads,
        Some(Chain(Sql.Logical.Op.And, conditions))
      )
    def ||(right: Condition[Row]): Condition[Row] =
      val conditions = joinedBy(Sql.Logical.Op.Or, left) ++ joinedBy(Sql.Logical.Op.Or, right)
      RowTerm(
        row => conditions.exists(_.valueIn(row)),
        balancedSql(Sql.Logical.Op.Or, conditions.map(_.sql)),
        left.reads ++ right.reads,
        Some(Chain(Sql.Logical.Op.Or, conditions))
      )
    def unary_! : Condition[Row] = left.derived(row => !left.valueIn(row), Sql.Not(left.sql))

  extension [Row, V](term: RowTerm[Row, V])
    /** Whether the field equals one of `values`. */
    def in(values: Iterable[V])(using form: StoredForm[V]): Condition[Row] =
      val searched = values.toSet[V]
      term.derived(
        row => searched.contains(term.valueIn(row)),
        inSql(term.sql, searched.toList.flatMap(form.scalar))
      )

    def <(bound: V)(using NumberForm[V]): Condition[Row] =
      ordered(term, Order.Below, bound)
    def <=(bound: V)(using NumberForm[V]): Condition[Row] =
      ordered(term, Order.AtMost, bound)
    def >(bound: V)(using NumberForm[V]): Condition[Row] =
      ordered(term, Order.Above, bound)
    def >=(bound: V)(using NumberForm[V]): Condition[Row] =
      ordered(term, Order.AtLeast, bound)

    def isBefore(bound: V)(using TimeForm[V]): Condition[Row] =
      ordered(term, Order.Below, bound)
    def isAfter(bound: V)(using TimeForm[V]): Condition[Row] =
      ordered(term, Order.Above, bound)

  extension [Row, V, Raw](term: RowTerm[Row, V])(using form: PrimitiveForm[V, Raw])
    def value: RowTerm[Row, Raw] = converted(term, form.unwrap)

  extension [Row, V](term: RowTerm[Row, V])(using form: DurationForm[V])
    def millis: RowTerm[Row, Long] = converted(term, form.millis)

  /** Text operations tell case and accents apart, as Scala does. */
  extension [Row](term: RowTerm[Row, String])
    def startsWith(prefix: String): Condition[Row] =
      term.derived(
        row => term.valueIn(row).startsWith(prefix),
        searchSql(prefix)(searched =>
          equalSql(call("instr", term.sql, searched), Some(StoredScalar.Integer(1)))
        )
      )
    def endsWith(suffix: String): Condition[Row] =
      term.derived(
        row => term.valueIn(row).endsWith(suffix),
        searchSql(suffix)(endsWithSql(term.sql, _))
      )
    @targetName("containsText")
    def contains(part: String): Condition[Row] =
      term.derived(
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
    def isEmpty: Condition[Row] = term.derived(term.valueIn(_).isEmpty, Sql.IsAbsent(term.sql))
    def isDefined: Condition[Row] = term.derived(term.valueIn(_).isDefined, Sql.IsPresent(term.sql))
    def nonEmpty: Condition[Row] = isDefined
    def contains(value: V)(using RowEquality[V, V]): Condition[Row] = exists(_ == value)

    /** Whether the field is present and its value satisfies `test`. */
    def exists(test: RowTerm[Row, V] => Condition[Row]): Condition[Row] =
      isDefined && test(present(term))

    /** Whether the field is absent or its value satisfies `test`. */
    def forall(test: RowTerm[Row, V] => Condition[Row]): Condition[Row] =
      isEmpty || test(present(term))

  private enum Order(val operator: Sql.Comparison.Op, val isBelow: Boolean):
    case Below extends Order(Sql.Comparison.Op.Lt, isBelow = true)
    case AtMost extends Order(Sql.Comparison.Op.Lte, isBelow = true)
    case Above extends Order(Sql.Comparison.Op.Gt, isBelow = false)
    case AtLeast extends Order(Sql.Comparison.Op.Gte, isBelow = false)

    def isMet[V](value: V, bound: V)(using ordering: Ordering[V]): Boolean = this match
      case Below => ordering.lt(value, bound)
      case AtMost => ordering.lteq(value, bound)
      case Above => ordering.gt(value, bound)
      case AtLeast => ordering.gteq(value, bound)

  private def ordered[Row, V](term: RowTerm[Row, V], order: Order, bound: V)(using
      form: OrderedForm[V]
  ): Condition[Row] =
    term.derived(
      row => order.isMet(term.valueIn(row), bound)(using form.ordering),
      orderedSql(term.sql, order, form.bound(bound))
    )

  private def orderedSql(column: Sql.Term[?], order: Order, bound: Bound): Sql.Term[Boolean] =
    bound match
      case Bound.At(scalar) => Sql.Comparison(column, order.operator, scalar.term)
      case Bound.JustAbove(scalar) =>
        val nearest = if order.isBelow then Order.AtMost else Order.Above
        Sql.Comparison(column, nearest.operator, scalar.term)
      case Bound.AboveAll => constantSql(order.isBelow)
      case Bound.BelowAll => constantSql(!order.isBelow)
      case Bound.Unordered => constantSql(false)

  // One JSON parameter, because SQLite limits how many a statement has.
  private def inSql(column: Sql.Term[?], scalars: List[StoredScalar]): Sql.Term[Boolean] =
    val values = StoredScalar.Text(Json.fromValues(scalars.map(_.toJson)).noSpaces)
    Sql.Fragment(
      Chunk(
        Sql.Fragment.Lit("("),
        Sql.Fragment.Embed(column),
        Sql.Fragment.Lit(" IN (SELECT \"value\" FROM json_each("),
        Sql.Fragment.Embed(values.term),
        Sql.Fragment.Lit(")))")
      )
    )

  private[read] def equalSql(
      column: Sql.Term[?],
      scalar: Option[StoredScalar]
  ): Sql.Term[Boolean] =
    scalar.fold(constantSql(false))(value =>
      Sql.Comparison(column, Sql.Comparison.Op.Eq, value.term)
    )

  // Keeps a condition on an absent field false, where SQL gives NULL.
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
    term.derived(row => convert(term.valueIn(row)), sameColumn(term.sql))

  // Only for a field already known to be present.
  private def present[Row, V](term: RowTerm[Row, Option[V]]): RowTerm[Row, V] =
    term.derived(row => term.valueIn(row).get, sameColumn(term.sql))

  private def sameColumn[Stored](column: Sql.Term[?]): Sql.Term[Stored] =
    column.asInstanceOf[Sql.Term[Stored]]

  // LIKE ignores the case of ASCII letters; instr and substr do not.
  private def call(name: String, arguments: Sql.Term[?]*): Sql.Term[StoredScalar] =
    Sql.FunctionCall(name, Chunk.from(arguments))

  // Compares bytes: with a negative start, substr stops at a NUL character.
  private def endsWithSql(
      column: Sql.Term[?],
      suffix: Sql.Term[StoredScalar]
  ): Sql.Term[Boolean] =
    val suffixBytes = bytes(suffix)
    val start = Sql.Fragment[StoredScalar](
      Chunk(Sql.Fragment.Lit("-"), Sql.Fragment.Embed(call("length", suffixBytes)))
    )
    Sql.Comparison(
      call("substr", bytes(column), start),
      Sql.Comparison.Op.Eq,
      suffixBytes
    )

  private def bytes(text: Sql.Term[?]): Sql.Term[StoredScalar] =
    Sql.Cast(text, SqlType.Type.Bytes)

  private def searchSql(text: String)(
      search: Sql.Term[StoredScalar] => Sql.Term[Boolean]
  ): Sql.Term[Boolean] =
    if text.isEmpty then constantSql(true) else search(StoredScalar.Text(text).term)
