package marcel.macros

import marcel.codec.EpochMillis
import marcel.core.RefTo
import marcel.forms.MarcelPrimitive
import marcel.read.{Comparison, RowCondition, RowFilter}

import io.circe.{Encoder, Json}

import java.time.{Instant, LocalDate}
import scala.quoted.*

/** Translates the lambda of [[RowFilter.of]] into a [[RowCondition]]. */
object RowFilterMacro:

  def filterImpl[A: Type](test: Expr[A => Boolean])(using Quotes): Expr[RowFilter[A]] =
    val condition = Translation[A]().ofLambda(test)
    '{ new RowFilter[A]($test, () => $condition) }

  private val comparisons = Map(
    "<" -> Comparison.Less,
    "<=" -> Comparison.LessOrEqual,
    ">" -> Comparison.Greater,
    ">=" -> Comparison.GreaterOrEqual,
    "isBefore" -> Comparison.Less,
    "isAfter" -> Comparison.Greater
  )

  private def mirrored(comparison: Comparison): Comparison = comparison match
    case Comparison.Less => Comparison.Greater
    case Comparison.LessOrEqual => Comparison.GreaterOrEqual
    case Comparison.Greater => Comparison.Less
    case Comparison.GreaterOrEqual => Comparison.LessOrEqual

  private given ToExpr[Comparison] with
    def apply(comparison: Comparison)(using Quotes): Expr[Comparison] = comparison match
      case Comparison.Less => '{ Comparison.Less }
      case Comparison.LessOrEqual => '{ Comparison.LessOrEqual }
      case Comparison.Greater => '{ Comparison.Greater }
      case Comparison.GreaterOrEqual => '{ Comparison.GreaterOrEqual }

  private final class Translation[A: Type](using val quotes: Quotes):
    import quotes.reflect.*

    /** A stored field as the lambda sees it: `tpe` is narrower than the field's declared type
      * inside `exists` and after `.value`.
      */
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

      def readsRow(tree: Tree): Boolean =
        new TreeAccumulator[Boolean]:
          def foldTree(found: Boolean, tree: Tree)(owner: Symbol): Boolean =
            found || tree.symbol == row || bound.contains(tree.symbol) ||
              foldOverTree(found, tree)(owner)
        .foldTree(false, tree)(Symbol.spliceOwner)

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
          Option.when(!readsRow(term))(term.changeOwner(Symbol.spliceOwner))

      bare(term) match
        case Select(inner, "unary_!") => '{ RowCondition.Not(${ condition(inner) }) }
        case Apply(Select(left, "&&"), List(right)) =>
          '{ RowCondition.and(${ condition(left) }, ${ condition(right) }) }
        case Apply(Select(left, "||"), List(right)) =>
          '{ RowCondition.or(${ condition(left) }, ${ condition(right) }) }
        case Value(constant) => '{ RowCondition.Constant(${ constant.asExprOf[Boolean] }) }
        case Apply(Select(Stored(field), "=="), List(Value(value))) => equality(field, value)
        case Apply(Select(Value(value), "=="), List(Stored(field))) => equality(field, value)
        case Apply(Select(Stored(field), "!="), List(Value(value))) =>
          '{ RowCondition.Not(${ equality(field, value) }) }
        case Apply(Select(Value(value), "!="), List(Stored(field))) =>
          '{ RowCondition.Not(${ equality(field, value) }) }
        case Apply(Select(Stored(field), operator), List(Value(value)))
            if comparisons.contains(operator) =>
          ordering(field, comparisons(operator), value)
        case Apply(Select(Value(value), operator), List(Stored(field)))
            if comparisons.contains(operator) =>
          ordering(field, mirrored(comparisons(operator)), value)
        case Select(OptionalField(field, _), "isEmpty") =>
          '{ RowCondition.isAbsent(${ Expr(field.name) }) }
        case Select(OptionalField(field, _), "isDefined" | "nonEmpty") =>
          '{ RowCondition.Not(RowCondition.isAbsent(${ Expr(field.name) })) }
        case Apply(
              TypeApply(Select(OptionalField(field, element), "contains"), _),
              List(Value(v))
            ) =>
          equality(field.copy(tpe = element), v)
        case Apply(Select(OptionalField(field, element), "exists"), List(Lambda(List(it), body))) =>
          val inner = translate(body, row, bound + (it.symbol -> field.copy(tpe = element)))
          '{
            RowCondition.and(RowCondition.Not(RowCondition.isAbsent(${ Expr(field.name) })), $inner)
          }
        case Apply(Select(OptionalField(field, element), "forall"), List(Lambda(List(it), body))) =>
          val inner = translate(body, row, bound + (it.symbol -> field.copy(tpe = element)))
          '{ RowCondition.or(RowCondition.isAbsent(${ Expr(field.name) }), $inner) }
        case Apply(TypeApply(Select(Value(values), "contains"), _), List(Stored(field))) =>
          membership(field, values, term)
        case Apply(Select(Value(values), "contains"), List(Stored(field))) =>
          membership(field, values, term)
        case Stored(field) if field.tpe =:= TypeRepr.of[Boolean] =>
          '{ RowCondition.Equals(${ Expr(field.name) }, Json.True) }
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

    /** The encoder of a type stored as one JSON scalar. */
    private def scalarEncoder[V: Type](position: Position): Expr[Encoder[V]] =
      val tpe = TypeRepr.of[V]
      val isRef = tpe.dealias.typeSymbol == TypeRepr.of[RefTo[Any]].typeSymbol
      if tpe =:= TypeRepr.of[Instant] then '{ EpochMillis.instantEncoder }.asExprOf[Encoder[V]]
      else if isPlainValue(tpe) || isRef || tpe =:= TypeRepr.of[LocalDate] ||
        MarcelEntityMacro.isStringEnumType(tpe) || Expr.summon[MarcelPrimitive[V]].isDefined
      then
        Expr
          .summon[Encoder[V]]
          .getOrElse(report.errorAndAbort(s"No Encoder[${tpe.show}] in scope.", position))
      else
        report.errorAndAbort(
          s"${tpe.show} is stored as nested JSON, which a database filter cannot compare. " +
            inMemoryAdvice,
          position
        )

    private def equality(field: Field, value: Term): Expr[RowCondition] =
      val name = Expr(field.name)
      optionElement(field.tpe) match
        case Some(element) if value.tpe <:< field.tpe =>
          element.asType match
            case '[v] =>
              val encoder = scalarEncoder[v](value.pos)
              '{ RowCondition.equalsOptional[v]($name, ${ value.asExprOf[Option[v]] }, $encoder) }
        case _ => '{ RowCondition.Equals($name, ${ encoded(field, value) }) }

    private def ordering(
        field: Field,
        comparison: Comparison,
        value: Term
    ): Expr[RowCondition] =
      '{
        RowCondition.Compares(
          ${ Expr(field.name) },
          ${ Expr(comparison) },
          ${ encoded(field, value) }
        )
      }

    /** `value` as JSON comparable with `field`: of the field's own type, or a number it widens to.
      */
    private def encoded(field: Field, value: Term): Expr[Json] =
      val valueType = value.tpe.widen
      val integers = List(TypeRepr.of[Int], TypeRepr.of[Long])
      def isInteger(tpe: TypeRepr) = integers.exists(_ =:= tpe)
      val isWidened = isInteger(valueType) &&
        (isInteger(field.tpe) || (field.tpe =:= TypeRepr.of[Double] &&
          valueType =:= TypeRepr.of[Int]))
      if valueType <:< field.tpe || isWidened then
        (if isWidened then valueType else field.tpe).asType match
          case '[v] =>
            val encoder = scalarEncoder[v](value.pos)
            '{ $encoder(${ value.asExprOf[v] }) }
      else
        report.errorAndAbort(
          s"'${field.name}' holds ${field.tpe.show}; compare it with that type, not " +
            s"${valueType.show}.",
          value.pos
        )

    private def membership(field: Field, values: Term, whole: Term): Expr[RowCondition] =
      field.tpe.asType match
        case '[v] if values.tpe <:< TypeRepr.of[IterableOnce[v]] =>
          val name = Expr(field.name)
          val elements = values.asExprOf[IterableOnce[v]]
          optionElement(field.tpe).map(_.asType) match
            case Some('[e]) =>
              val encoder = scalarEncoder[e](values.pos)
              '{
                RowCondition.oneOf[Option[e]](
                  $name,
                  ${ elements.asExprOf[IterableOnce[Option[e]]] },
                  _.fold(Json.Null)($encoder(_))
                )
              }
            case _ =>
              val encoder = scalarEncoder[v](values.pos)
              '{ RowCondition.oneOf[v]($name, $elements, $encoder(_)) }
        case _ => refuse(whole)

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
