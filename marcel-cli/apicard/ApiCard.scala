package marcel.cli.apicard

import io.circe.Codec
import marcel.cli.contract.model.*
import marcel.cli.inspection.inventory.*
import marcel.cli.inspection.readers.*
import marcel.cli.inspection.tasty.*
import marcel.cli.report.*

final case class CardError(
    code: String,
    variant: OperationErrorVariant,
    owner: Option[String],
    source: SourceLocation
) derives Codec.AsObject

final case class CardEntity(
    ref: String,
    fields: List[ActualField],
    unique: List[ActualUnique],
    ownership: Option[String],
    boundedness: Boundedness,
    readVisibility: ActualVisibility,
    isInSchema: Boolean,
    lifecycle: Option[ActualLifecycle],
    source: SourceLocation
) derives Codec.AsObject

final case class CardCommand(
    wireName: SpecWireName,
    specRef: String,
    argumentsRef: String,
    arguments: List[ActualField],
    access: SpecAccess,
    errorCodes: List[CardError],
    isHandlerRegistered: Boolean,
    source: SourceLocation
) derives Codec.AsObject

final case class CardQuery(
    wireName: SpecWireName,
    specRef: String,
    argumentsRef: String,
    arguments: List[ActualField],
    resultType: Option[String],
    access: SpecAccess,
    errorCodes: List[CardError],
    isHandlerRegistered: Boolean,
    source: SourceLocation
) derives Codec.AsObject

final case class CardEffect(
    ref: String,
    fields: List[ActualField],
    delivery: EffectDeliveryDeclaration,
    source: SourceLocation
) derives Codec.AsObject

// Exclusions distinguish unsupported surfaces from empty inventories.
final case class CardExclusion(surface: String, reason: String) derives Codec.AsObject

final case class ApiCard(
    cardVersion: Int = 1,
    entities: List[CardEntity] = Nil,
    commands: List[CardCommand] = Nil,
    queries: List[CardQuery] = Nil,
    liveQueries: List[CardQuery] = Nil,
    effects: List[CardEffect] = Nil,
    temporalRules: List[ActualTemporalRule] = Nil,
    writeConstraints: List[ActualWriteConstraint] = Nil,
    errorCatalog: List[CardError] = Nil,
    enums: List[ActualEnum] = Nil,
    products: List[ActualProduct] = Nil,
    access: List[ActualAccessDeclaration] = Nil,
    outOfScope: List[CardExclusion] = Nil
) derives Codec.AsObject:

  def renderHuman: String = ApiCardRendering.render(this)

object ApiCard:

  val jvmExclusions: List[CardExclusion] = List(
    CardExclusion(
      "page Model/Msg/init/update",
      "Pages are a Scala.js-only surface. Reading them needs a second cross-platform compile, and " +
        "a page's Model/Msg are page-local types whose signatures say little without their bodies."
    ),
    CardExclusion(
      "routes",
      "The URL route table is declared in Scala.js sources, which this card does not compile."
    ),
    CardExclusion(
      "command error codes not declared as OperationError literals",
      "A code built from a computed string cannot be read statically; only literal `code` " +
        "arguments of an OperationError member or of an invariant's `.code` are listed."
    )
  )

  def from(snapshot: AppContractSnapshot, facts: ApiCardFacts): ApiCard =
    val declaredNameBySpec = facts.specNameDeclarations.map(entry => entry.specRef -> entry).toMap
    val schemaEntities = snapshot.schemaEntities.toSet
    val lifecycleByEntity = snapshot.lifecycles.map(value => value.entityRef -> value).toMap
    val handlerRefsByOperation = snapshot.handlers
      .flatMap(handler => handler.operationRefs.map(_ -> handler))
      .groupBy((operationRef, _) => operationRef)
      .view
      .mapValues(_.map((_, handler) => handler))
      .toMap

    // Shared errors do not belong to each operation.
    def errorsOf(specRef: String): List[CardError] =
      val owners = (specRef :: handlerRefsByOperation.getOrElse(specRef, Nil).map(_.ref)).toSet
      facts.errorCodes
        .filter(_.owner.exists(owners))
        .map(entry => CardError(entry.code, entry.variant, entry.owner, entry.source))
        .distinctBy(_.code)
        .sortBy(_.code)

    def isRegistered(specRef: String): Boolean =
      handlerRefsByOperation.getOrElse(specRef, Nil).exists(_.registered)

    val commands = snapshot.operations
      .filter(_.kind == OperationKind.Command)
      .map(operation =>
        CardCommand(
          wireName = WireName.of(operation.ref, declaredNameBySpec.get(operation.ref)),
          specRef = operation.ref,
          argumentsRef = operation.argumentRef.getOrElse(operation.ref),
          arguments = operation.arguments,
          access = operation.access,
          errorCodes = errorsOf(operation.ref),
          isHandlerRegistered = isRegistered(operation.ref),
          source = operation.specSource
        )
      )
      .sortBy(_.specRef)

    def queriesOf(kind: OperationKind): List[CardQuery] = snapshot.operations
      .filter(_.kind == kind)
      .map(operation =>
        CardQuery(
          wireName = WireName.of(operation.ref, declaredNameBySpec.get(operation.ref)),
          specRef = operation.ref,
          argumentsRef = operation.argumentRef.getOrElse(operation.ref),
          arguments = operation.arguments,
          resultType = operation.resultType.map(_.contractSpelling),
          access = operation.access,
          errorCodes = errorsOf(operation.ref),
          isHandlerRegistered = isRegistered(operation.ref),
          source = operation.specSource
        )
      )
      .sortBy(_.specRef)

    ApiCard(
      entities = snapshot.entities
        .map(entity =>
          CardEntity(
            ref = entity.ref,
            fields = entity.fields,
            unique = entity.unique,
            ownership = entity.ownership,
            boundedness = entity.boundedness,
            readVisibility = entity.visibility,
            isInSchema = schemaEntities(entity.ref),
            lifecycle = lifecycleByEntity.get(entity.ref),
            source = entity.source
          )
        )
        .sortBy(_.ref),
      commands = commands,
      queries = queriesOf(OperationKind.ExternalQuery),
      liveQueries = queriesOf(OperationKind.LiveQuery),
      effects = facts.effects
        .map(effect => CardEffect(effect.ref, effect.fields, effect.delivery, effect.source))
        .sortBy(_.ref),
      temporalRules = snapshot.temporalRules,
      writeConstraints = snapshot.writeConstraints,
      errorCatalog = facts.errorCodes
        .map(entry => CardError(entry.code, entry.variant, entry.owner, entry.source))
        .distinctBy(_.code)
        .sortBy(_.code),
      enums = snapshot.enums,
      products =
        snapshot.products.filterNot(product => snapshot.entities.exists(_.ref == product.ref)),
      access = snapshot.access,
      outOfScope = jvmExclusions
    )
