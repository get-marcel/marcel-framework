package marcel.macros

import marcel.core.RefTo

import scala.quoted.*

private[marcel] object ContextRefMacro:
  def extractor[A: Type](using quotes: Quotes): Expr[A => List[marcel.core.Ref]] =
    import quotes.reflect.*

    val owner = TypeRepr.of[A]
    val refToSymbol = TypeRepr.of[RefTo[Any]].typeSymbol
    val optionSymbol = TypeRepr.of[Option[Any]].typeSymbol
    val listSymbol = TypeRepr.of[List[Any]].typeSymbol
    val contributions = owner.typeSymbol.caseFields.flatMap { field =>
      def appliedArgument(tpe: TypeRepr, symbol: Symbol): Option[TypeRepr] =
        tpe match
          case AppliedType(constructor, List(argument)) if constructor.typeSymbol == symbol =>
            Some(argument)
          case _
              if tpe.typeSymbol != refToSymbol &&
                tpe.typeSymbol != tpe.dealias.typeSymbol =>
            appliedArgument(tpe.dealias, symbol)
          case _ => None

      def refType(tpe: TypeRepr): Option[TypeRepr] = appliedArgument(tpe, refToSymbol)

      val fieldType = owner.memberType(field)
      refType(fieldType) match
        case Some(entity) =>
          entity.asType match
            case '[entityType] =>
              Some((value: Expr[A]) =>
                val ref = Select.unique(value.asTerm, field.name).asExprOf[RefTo[entityType]]
                '{ List($ref.toRef) }
              )
        case None =>
          appliedArgument(fieldType, optionSymbol)
            .flatMap(inner =>
              refType(inner)
                .map(entity => (entity, false))
                .orElse(
                  appliedArgument(inner, listSymbol).flatMap(refType).map(entity => (entity, true))
                )
            )
            .map { case (entity, isList) =>
              entity.asType match
                case '[entityType] =>
                  (value: Expr[A]) =>
                    if isList then
                      val refs = Select
                        .unique(value.asTerm, field.name)
                        .asExprOf[Option[List[RefTo[entityType]]]]
                      '{ $refs.toList.flatten.map(_.toRef) }
                    else
                      val ref = Select
                        .unique(value.asTerm, field.name)
                        .asExprOf[Option[RefTo[entityType]]]
                      '{ $ref.map(_.toRef).toList }
            }
            .orElse(
              appliedArgument(fieldType, listSymbol)
                .flatMap(refType)
                .map(_.asType match
                  case '[entityType] =>
                    (value: Expr[A]) =>
                      val refs = Select
                        .unique(value.asTerm, field.name)
                        .asExprOf[List[RefTo[entityType]]]
                      '{ $refs.map(_.toRef) })
            )
    }

    '{ (value: A) =>
      ${
        contributions.foldLeft('{ List.empty[marcel.core.Ref] })((refs, next) =>
          '{ $refs ++ ${ next('value) } }
        )
      }
    }
