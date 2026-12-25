package marcel.cli.contract.model

/** A case class derived from an anonymous object shape. */
private[cli] final case class DerivedProduct(name: String, fields: List[Field])

/** Adds the owning contract location to a derived product. */
private[cli] final case class DerivedProductSite(
    product: DerivedProduct,
    path: String,
    ownerRef: String
)

/** Derives the Scala names emitted for anonymous object shapes. */
private[cli] object DerivedProducts:

  def operationStem(operationRef: String): String =
    operationRef.stripSuffix("Command").stripSuffix("Query")

  def nested(ownerName: String, fieldName: String): String = ownerName + pascal(fieldName)

  /** The handler object scaffolding generates for an operation or transition ref. */
  def handlerName(operationRef: String): String = s"${operationStem(operationRef)}Handler"

  /** Each handler name scaffolding generates, with what it handles. */
  def generatedHandlers(document: ContractDocument): Map[String, String] =
    val operations = document.operations.map(operation =>
      handlerName(operation.ref) -> s"the handler of use case ${operation.id}"
    )
    val doors = document.transitions.collect {
      case (entity, transition) if !document.isDriven(entity.id, transition.id) =>
        handlerName(transition.ref) -> s"the handler of transition ${entity.id}.${transition.id}"
    }
    (operations ++ doors).toMap

  /** List results use the innermost object name regardless of list nesting. */
  def resultRoot(query: UseCase.Query): String =
    val stem = operationStem(query.ref)
    query.result match
      case _: ValueShape.ListOf => s"${stem}Item"
      case _ => s"${stem}Result"

  def ofOperation(operation: UseCase.Operation): List[DerivedProduct] =
    val arguments = operation.args.flatMap {
      case field: Field => in(field.`type`, nested(operation.ref, field.name))
      case _: PatchArgument => Nil
    }
    val result = operation match
      case query: UseCase.Query => in(query.result, resultRoot(query))
      case _: UseCase.Command => Nil
    arguments ++ result

  def ofEntity(entity: Entity): List[DerivedProduct] =
    entity.fields.flatMap(field => in(field.`type`, nested(entity.ref, field.name)))

  def in(shape: ValueShape, name: String): List[DerivedProduct] = shape match
    case ValueShape.ObjectOf(fields) =>
      DerivedProduct(name, fields) ::
        fields.flatMap(field => in(field.`type`, nested(name, field.name)))
    case ValueShape.ListOf(items, _, _) => in(items, name)
    case _ => Nil

  def all(document: ContractDocument): List[DerivedProductSite] =
    val entities = document.positionedEntities.flatMap((entity, path) =>
      ofEntity(entity).map(DerivedProductSite(_, s"$path.fields", entity.ref))
    )
    val operations = document.operations.flatMap(operation =>
      ofOperation(operation).map(
        DerivedProductSite(_, document.useCasePath(operation), operation.ref)
      )
    )
    entities ++ operations

  private def pascal(value: String): String =
    if value.isEmpty then value else value.head.toUpper.toString + value.tail
