package marcel.macros

import marcel.core.RefTo
import marcel.forms.MarcelPrimitive
import marcel.read.{Comparison, RowCondition, RowFilter, StoredScalar}

import io.circe.Encoder

import java.time.{Instant, LocalDate}
import scala.collection.SortedSet
import scala.collection.immutable.NumericRange
import scala.quoted.*

/** Translates the lambda of `RowFilter.of` into a [[RowCondition]]. */
object RowFilterMacro:

  def filterImpl[A: Type](test: Expr[A => Boolean])(using Quotes): Expr[RowFilter[A]] =
    val condition = Translation[A]().ofLambda(test)
    '{ RowFilter.paired[A]($test, () => $condition) }

  private val numberComparisons = Map(
    "<" -> Comparison.Less,
    "<=" -> Comparison.LessOrEqual,
    ">" -> Comparison.Greater,
    ">=" -> Comparison.GreaterOrEqual
  )

  private val timeComparisons =
    Map("isBefore" -> Comparison.Less, "isAfter" -> Comparison.Greater)

  private given ToExpr[Comparison] with
    def apply(comparison: Comparison)(using Quotes): Expr[Comparison] = comparison match
      case Comparison.Less => '{ Comparison.Less }
      case Comparison.LessOrEqual => '{ Comparison.LessOrEqual }
      case Comparison.Greater => '{ Comparison.Greater }
      case Comparison.GreaterOrEqual => '{ Comparison.GreaterOrEqual }

  private final class Translation[A: Type](using val quotes: Quotes):
    import quotes.reflect.*

    // tpe narrows the declared type inside exists and after .value.
    private final case class Field(name: String, tpe: TypeRepr)

    private type Fields = Map[Symbol, Field]

    private val rowType = TypeRepr.of[A]

    def ofLambda(test: Expr[A => Boolean]): Expr[RowCondition] = bare(test.asTerm) match
      case Lambda(List(row), body) => translate(body, row.symbol, Map.empty)
      case other =>
        report.errorAndAbort(
          "Write this filter as a lambda, such as `_.status == Status.Open`, so that it can run " +
            "in the database.",
          other.pos
        )

    private def bare(term: Term): Term = term match
      case Inlined(_, Nil, inner) => bare(inner)
      case Block(Nil, inner) => bare(inner)
      case Typed(inner, _) => bare(inner)
      case other => other

    private def translate(term: Term, row: Symbol, bound: Fields): Expr[RowCondition] =
      def condition(inner: Term) = translate(inner, row, bound)

      def isRowFree(tree: Tree): Boolean =
        new TreeAccumulator[Boolean]:
          def foldTree(isFree: Boolean, tree: Tree)(owner: Symbol): Boolean =
            isFree && tree.symbol != row && !bound.contains(tree.symbol) &&
              foldOverTree(isFree, tree)(owner)
        .foldTree(true, tree)(Symbol.spliceOwner)

      def isPrimitiveValue(method: Symbol): Boolean =
        method.name == "value" &&
          (method.owner.fullName.startsWith("marcel.values.") ||
            method.owner == TypeRepr.of[RefTo.type].typeSymbol)

      object Stored:
        def unapply(term: Term): Option[Field] = bare(term) match
          case Select(source, name) if bare(source).symbol == row =>
            rowType.typeSymbol.caseFields
              .find(_.name == name)
              .map(field => Field(name, rowType.memberType(field).widen))
          case ident: Ident => bound.get(ident.symbol)
          case Apply(method, List(Stored(field)))
              if isPrimitiveValue(method.symbol) && isPlainValue(term.tpe.widen) =>
            Some(field.copy(tpe = term.tpe.widen))
          case _ => None

      object OptionalField:
        def unapply(term: Term): Option[(Field, TypeRepr)] = term match
          case Stored(field) => optionElement(field.tpe).map(field -> _)
          case _ => None

      object Value:
        def unapply(term: Term): Option[Term] =
          Option.when(isRowFree(term))(term.changeOwner(Symbol.spliceOwner))

      object Ordered:
        def unapply(term: Term): Option[(Field, Comparison, Term)] = term match
          case Apply(Select(Stored(field), operator), List(Value(bound))) =>
            comparisonOf(field, operator).map((field, _, bound))
          case Apply(Select(Value(bound), operator), List(Stored(field))) =>
            comparisonOf(field, operator).map(comparison => (field, comparison.mirrored, bound))
          case _ => None

      bare(term) match
        case Value(constant) => '{ RowCondition.Constant(${ constant.asExprOf[Boolean] }) }
        case Select(inner, "unary_!") => '{ RowCondition.not(${ condition(inner) }) }
        case Apply(Select(left, "&&"), List(right)) =>
          '{ RowCondition.and(${ condition(left) }, ${ condition(right) }) }
        case Apply(Select(left, "||"), List(right)) =>
          '{ RowCondition.or(${ condition(left) }, ${ condition(right) }) }
        case Apply(Select(Stored(field), "=="), List(Value(value))) => equality(field, value)
        case Apply(Select(Value(value), "=="), List(Stored(field))) => equality(field, value)
        case Apply(Select(Stored(field), "!="), List(Value(value))) =>
          '{ RowCondition.not(${ equality(field, value) }) }
        case Apply(Select(Value(value), "!="), List(Stored(field))) =>
          '{ RowCondition.not(${ equality(field, value) }) }
        case Ordered(field, comparison, bound) => ordering(field, comparison, bound)
        case Select(OptionalField(field, _), "isEmpty") =>
          '{ RowCondition.Absent(${ Expr(field.name) }) }
        case Select(OptionalField(field, _), "isDefined" | "nonEmpty") =>
          '{ RowCondition.present(${ Expr(field.name) }) }
        case Apply(
              TypeApply(Select(OptionalField(field, element), "contains"), _),
              List(Value(v))
            ) =>
          equality(field.copy(tpe = element), v)
        case Apply(Select(OptionalField(field, element), "exists"), List(Lambda(List(it), body))) =>
          val inner = translate(body, row, bound + (it.symbol -> field.copy(tpe = element)))
          '{ RowCondition.and(RowCondition.present(${ Expr(field.name) }), $inner) }
        case Apply(Select(OptionalField(field, element), "forall"), List(Lambda(List(it), body))) =>
          val inner = translate(body, row, bound + (it.symbol -> field.copy(tpe = element)))
          '{ RowCondition.or(RowCondition.Absent(${ Expr(field.name) }), $inner) }
        case Apply(TypeApply(Select(Value(values), "contains"), _), List(Stored(field))) =>
          membership(field, values, term)
        case Apply(Select(Value(values), "contains"), List(Stored(field))) =>
          membership(field, values, term)
        case Stored(field) if field.tpe =:= TypeRepr.of[Boolean] =>
          '{ RowCondition.Equals(${ Expr(field.name) }, StoredScalar.Bool(true)) }
        case other => refuse(other)

    private def optionElement(tpe: TypeRepr): Option[TypeRepr] = tpe.dealias match
      case AppliedType(option, List(element)) if option =:= TypeRepr.of[Option] => Some(element)
      case _ => None

    private def isPlainValue(tpe: TypeRepr): Boolean =
      List(
        TypeRepr.of[String],
        TypeRepr.of[Int],
        TypeRepr.of[Long],
        TypeRepr.of[Double],
        TypeRepr.of[Boolean]
      ).exists(_ =:= tpe)

    private def isNumber(tpe: TypeRepr): Boolean =
      isInteger(tpe) || tpe =:= TypeRepr.of[Double]

    private def isInteger(tpe: TypeRepr): Boolean =
      tpe =:= TypeRepr.of[Int] || tpe =:= TypeRepr.of[Long]

    private def comparisonOf(field: Field, operator: String): Option[Comparison] =
      if isNumber(field.tpe) then numberComparisons.get(operator)
      else if field.tpe =:= TypeRepr.of[Instant] || field.tpe =:= TypeRepr.of[LocalDate] then
        timeComparisons.get(operator)
      else None

    private def storedForm[V: Type](position: Position): Expr[V => Option[StoredScalar]] =
      val tpe = TypeRepr.of[V]
      val isRef = tpe.dealias.typeSymbol == TypeRepr.of[RefTo[Any]].typeSymbol
      val form =
        if tpe =:= TypeRepr.of[Instant] then '{ StoredScalar.ofInstant }
        else if tpe =:= TypeRepr.of[Double] then '{ StoredScalar.ofDouble }
        else if isPlainValue(tpe) || isRef || tpe =:= TypeRepr.of[LocalDate] ||
          MarcelEntityMacro.isStringEnumType(tpe) || Expr.summon[MarcelPrimitive[V]].isDefined
        then
          val encoder = Expr
            .summon[Encoder[V]]
            .getOrElse(report.errorAndAbort(s"No Encoder[${tpe.show}] in scope.", position))
          '{ StoredScalar.encoded[V]($encoder) }
        else
          report.errorAndAbort(
            s"${tpe.show} is stored as nested JSON, which a database filter cannot compare. " +
              inMemoryAdvice,
            position
          )
      form.asExprOf[V => Option[StoredScalar]]

    private def equality(field: Field, value: Term): Expr[RowCondition] =
      val name = Expr(field.name)
      optionElement(field.tpe) match
        case Some(element) if value.tpe <:< field.tpe =>
          element.asType match
            case '[v] =>
              val option = value.asExprOf[Option[v]]
              '{ RowCondition.equalToOption[v]($name, $option, ${ storedForm[v](value.pos) }) }
        case _ =>
          comparedType(field, value).asType match
            case '[v] =>
              val form = storedForm[v](value.pos)
              '{ RowCondition.equalTo($name, $form(${ value.asExprOf[v] })) }

    private def ordering(field: Field, comparison: Comparison, bound: Term): Expr[RowCondition] =
      val name = Expr(field.name)
      val operator = Expr(comparison)
      comparedType(field, bound).asType match
        case '[Int] if field.tpe =:= TypeRepr.of[Double] =>
          '{ RowCondition.compares($name, $operator, ${ bound.asExprOf[Int] }.toDouble) }
        case '[Int] =>
          '{ RowCondition.compares($name, $operator, ${ bound.asExprOf[Int] }.toLong) }
        case '[Long] => '{ RowCondition.compares($name, $operator, ${ bound.asExprOf[Long] }) }
        case '[Double] => '{ RowCondition.compares($name, $operator, ${ bound.asExprOf[Double] }) }
        case '[LocalDate] =>
          '{ RowCondition.compares($name, $operator, ${ bound.asExprOf[LocalDate] }) }
        case '[Instant] =>
          '{ RowCondition.compares($name, $operator, ${ bound.asExprOf[Instant] }) }
        case _ => refuse(bound)

    // The field's own type, or a number type that widens to it.
    private def comparedType(field: Field, value: Term): TypeRepr =
      val valueType = value.tpe.widen
      val isWidened = isInteger(valueType) &&
        (isInteger(field.tpe) ||
          (field.tpe =:= TypeRepr.of[Double] && valueType =:= TypeRepr.of[Int]))
      if isWidened then valueType
      else if valueType <:< field.tpe then field.tpe
      else
        report.errorAndAbort(
          s"'${field.name}' holds ${field.tpe.show}; compare it with that type, not " +
            s"${valueType.show}.",
          value.pos
        )

    private def membership(field: Field, values: Term, whole: Term): Expr[RowCondition] =
      val name = Expr(field.name)
      field.tpe.asType match
        case '[v] if isSearchedByEquality[v](values) =>
          optionElement(field.tpe).map(_.asType) match
            case Some('[e]) =>
              val options = values.asExprOf[IterableOnce[Option[e]]]
              '{ RowCondition.oneOfOptions[e]($name, $options, ${ storedForm[e](values.pos) }) }
            case _ =>
              val elements = values.asExprOf[IterableOnce[v]]
              '{ RowCondition.oneOf[v]($name, $elements, ${ storedForm[v](values.pos) }) }
        case _ => refuse(whole)

    private def isSearchedByEquality[V: Type](values: Term): Boolean =
      if values.tpe <:< TypeRepr.of[Range] || values.tpe <:< TypeRepr.of[NumericRange[?]] then
        report.errorAndAbort(
          "A range would send every number in it to the database. Compare the field with the ends " +
            "of the range: `row.size >= 1 && row.size <= 9`.",
          values.pos
        )
      else if values.tpe <:< TypeRepr.of[SortedSet[?]] then
        report.errorAndAbort(
          "A sorted set looks values up by its ordering, and the database by equality. Write " +
            "`.toList.contains(...)`.",
          values.pos
        )
      else
        List(
          TypeRepr.of[collection.Set[V]],
          TypeRepr.of[collection.Seq[V]],
          TypeRepr.of[Option[V]]
        ).exists(values.tpe <:< _)

    private def refuse(term: Term): Nothing =
      val source = term.pos.sourceCode.getOrElse(term.show)
      report.errorAndAbort(
        s"'$source' cannot run in the database. A filter compares stored fields with values: ==, " +
          "<, isBefore, contains, isEmpty and exists, joined by &&, || and !. " + inMemoryAdvice,
        term.pos
      )

    private def inMemoryAdvice: String =
      "To decode every row and test it in memory, write `.all.filter(...)`; in a read rule, " +
        "write `ReadPredicate.auth((row, _) => ...)`."
