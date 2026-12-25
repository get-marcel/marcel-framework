package marcel.macros

import marcel.entity.MarcelEntity
import marcel.read.{EntityView, PartialEntityView, TypedDb}

import scala.deriving.Mirror
import scala.quoted.*

/** Macro implementation for `TypedDb[S].selectDynamic(name)`. Reads the named-tuple type `S` at the
  * call site, finds the element type matching the requested label, and emits an
  * `EntityView[<elem>]` constructed from the schema's `MarcelEntity` instance.
  *
  * Same trick Scala 3 named tuples use: `transparent inline def selectDynamic` propagates a precise
  * return type through the macro, so `db.users: EntityView[User]` typechecks without any structural
  * refinement on the alias `type Db = TypedDb[Schema]`.
  */
object TypedDbMacro:

  def selectImpl[S: Type](
      self: Expr[TypedDb[S]],
      nameExpr: Expr[String]
  )(using q: Quotes): Expr[Any] =
    import q.reflect.*

    val name: String = nameExpr.value.getOrElse {
      report.errorAndAbort(
        s"TypedDb[${TypeRepr.of[S].show}].selectDynamic expected a literal label, got: ${nameExpr.show}"
      )
    }

    val mirrorTpe = TypeRepr.of[Mirror.ProductOf[S]]
    val mirrorTerm = Implicits.search(mirrorTpe) match
      case s: ImplicitSearchSuccess => s.tree
      case failure: ImplicitSearchFailure =>
        report.errorAndAbort(
          s"TypedDb[${TypeRepr.of[S].show}].$name: requires a Mirror.ProductOf for the schema. " +
            s"Declare the schema as a named tuple, e.g. `type Schema = (users: User, projects: Project)`. " +
            s"Search failure: ${failure.explanation}"
        )

    val labels = readStringTuple(TypeSelect(mirrorTerm, "MirroredElemLabels").tpe)
    val elemTypes = readTypeTuple(TypeSelect(mirrorTerm, "MirroredElemTypes").tpe)

    if labels.length != elemTypes.length then
      report.errorAndAbort(
        s"TypedDb[${TypeRepr.of[S].show}]: schema mirror returned ${labels.length} labels but ${elemTypes.length} types"
      )

    labels.zip(elemTypes).find(_._1 == name) match
      case None =>
        report.errorAndAbort(
          s"TypedDb[${TypeRepr.of[S].show}] has no entity '$name'. " +
            s"Known: ${labels.mkString(", ")}"
        )
      case Some((_, t)) =>
        t.asType match
          case '[a] =>
            val me = Expr
              .summon[MarcelEntity[a]]
              .getOrElse(
                report.errorAndAbort(
                  s"TypedDb[${TypeRepr.of[S].show}].$name: no `given MarcelEntity[${t.show}]` in scope. " +
                    s"Add `derives MarcelCodec, MarcelEntity` to the case class."
                )
              )
            if MarcelEntityMacro.hasUnboundedAnnotation(t.typeSymbol) then
              '{ new PartialEntityView[a]($self, ${ me }.entityDef) }
            else '{ new EntityView[a]($self, ${ me }.entityDef) }

  private def readStringTuple(using q: Quotes)(tpe: q.reflect.TypeRepr): List[String] =
    import q.reflect.*
    tpe.dealias match
      case AppliedType(_, List(head, tail)) =>
        val s = head.dealias match
          case ConstantType(StringConstant(v)) => v
          case other =>
            report.errorAndAbort(s"expected string singleton in schema labels, got: ${other.show}")
        s :: readStringTuple(tail)
      case other =>
        if other =:= TypeRepr.of[EmptyTuple] then Nil
        else report.errorAndAbort(s"expected tuple of string labels, got: ${other.show}")

  private def readTypeTuple(using q: Quotes)(tpe: q.reflect.TypeRepr): List[q.reflect.TypeRepr] =
    import q.reflect.*
    tpe.dealias match
      case AppliedType(_, List(head, tail)) =>
        head :: readTypeTuple(tail)
      case other =>
        if other =:= TypeRepr.of[EmptyTuple] then Nil
        else report.errorAndAbort(s"expected tuple of types, got: ${other.show}")
