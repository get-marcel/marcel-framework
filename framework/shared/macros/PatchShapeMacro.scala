package marcel.macros

import marcel.entity.{MarcelEntity, PatchShape}

import scala.quoted.*

object PatchShapeMacro:

  def checkedEntity[S: Type](using q: Quotes): Expr[MarcelEntity[?]] =
    import q.reflect.*
    import ShapeFieldProblem.*

    val shapeTpe = TypeRepr.of[S].dealias
    val shapeSym = shapeTpe.typeSymbol
    val entityTpe = shapeTpe.baseType(TypeRepr.of[PatchShape].typeSymbol) match
      case AppliedType(_, List(entity)) => entity
      case _ => report.errorAndAbort(s"${shapeSym.name} must extend PatchShape[<Entity>].")
    val entitySym = entityTpe.typeSymbol
    val prefix = s"PatchShape ${shapeSym.name} of ${entitySym.name}"
    if MarcelEntityMacro.isFrameworkSystemEntity(entitySym) then
      report.errorAndAbort(
        s"$prefix: ${entitySym.name} is a system entity the app cannot edit; " +
          "put editable user data on the app's UserProfile entity."
      )
    val entityFields = entitySym.caseFields.map(f => f.name -> entityTpe.memberType(f)).toMap
    val ownerField = MarcelEntityMacro.ownedByFieldOf(entitySym)

    shapeSym.caseFields.foreach { field =>
      val name = field.name
      val fieldTpe = shapeTpe.memberType(field)
      ShapeFieldProblem.of(name, fieldTpe, entityFields, ownerField, _ =:= _) match
        case Some(FrameworkManaged) =>
          report.errorAndAbort(s"$prefix: '$name' is managed by the runtime.")
        case Some(OwnerField) =>
          report.errorAndAbort(s"$prefix: '$name' is the @ownedBy owner field.")
        case Some(NotOnEntity) =>
          report.errorAndAbort(s"$prefix: ${entitySym.name} has no field '$name'.")
        case Some(OtherType) =>
          report.errorAndAbort(
            s"$prefix: '$name' is ${fieldTpe.show(using Printer.TypeReprShortCode)} here " +
              s"but ${entityFields(name).show(using Printer.TypeReprShortCode)} on " +
              s"${entitySym.name}."
          )
        case None => ()
      SensitiveArgFieldsMacro
        .sensitivePath(fieldTpe, List(name))
        .foreach(path =>
          report.errorAndAbort(s"$prefix: '${path.mkString(".")}' holds a SensitiveValue.")
        )
    }
    entityTpe.asType match
      case '[entity] =>
        Expr
          .summon[MarcelEntity[entity]]
          .getOrElse(
            report.errorAndAbort(s"$prefix: ${entitySym.name} needs `derives MarcelEntity`.")
          )
