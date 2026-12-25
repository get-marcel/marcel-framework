package marcel.macros

import scala.quoted.*

private[macros] enum ShapeFieldProblem:
  case FrameworkManaged, OwnerField, NotOnEntity, OtherType

private[macros] object ShapeFieldProblem:

  def of(using
      q: Quotes
  )(
      name: String,
      shapeType: q.reflect.TypeRepr,
      entityFields: Map[String, q.reflect.TypeRepr],
      ownerField: Option[String],
      typesMatch: (q.reflect.TypeRepr, q.reflect.TypeRepr) => Boolean
  ): Option[ShapeFieldProblem] =
    if MarcelEntityMacro.frameworkFieldNames.contains(name) then Some(FrameworkManaged)
    else if ownerField.contains(name) then Some(OwnerField)
    else
      entityFields.get(name) match
        case None => Some(NotOnEntity)
        case Some(entityType) if !typesMatch(entityType, shapeType) => Some(OtherType)
        case Some(_) => None
