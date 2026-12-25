package marcel.cli.contract.model

import cats.data.{NonEmptyList, NonEmptySet}
import cats.Order
import io.circe.{Codec, Decoder, DecodingFailure, Encoder, HCursor, Json}
import io.circe.derivation.{Configuration, ConfiguredCodec}
import io.circe.syntax.*
import marcel.forms.IntervalEndpoint
import marcel.policy.PermissionScope
import marcel.values.IntervalEnd
import marcel.cli.naming.*

final case class ContractDocument(
    schemaVersion: Int,
    header: Option[AppHeader],
    model: ContractModel,
    domains: List[Domain],
    temporalRules: List[ContractTemporalRule],
    decisions: List[ContractDecision],
    accessPolicy: Option[AccessPolicyDeclaration] = None
):
  def allCases: List[UseCase] = domains.flatMap(_.cases.flatMap(c => c :: c.subcases))
  lazy val operations: List[UseCase.Operation] =
    allCases.collect { case operation: UseCase.Operation => operation }
  lazy val commands: List[UseCase.Command] =
    allCases.collect { case command: UseCase.Command => command }
  lazy val navigations: List[UseCase.Navigation] =
    allCases.collect { case navigation: UseCase.Navigation => navigation }
  def allRules: List[Rule] = domains.flatMap(_.rules)
  def isInitialized: Boolean =
    header.nonEmpty || accessPolicy.nonEmpty || model.entities.nonEmpty ||
      model.enums.nonEmpty || model.roles.nonEmpty || domains.nonEmpty || temporalRules.nonEmpty

  lazy val positionedEntities: List[(Entity, String)] =
    model.entities.zipWithIndex.map((entity, index) => entity -> s"model.entities[$index]")

  lazy val positionedEnums: List[(ContractEnum, String)] =
    model.enums.zipWithIndex.map((enumeration, index) => enumeration -> s"model.enums[$index]")

  lazy val positionedRules: List[(Rule, String)] =
    domains.zipWithIndex.flatMap((domain, domainIndex) =>
      domain.rules.zipWithIndex.map((rule, index) => rule -> s"domains[$domainIndex].rules[$index]")
    )

  lazy val positionedTemporalRules: List[(ContractTemporalRule, String)] =
    temporalRules.zipWithIndex.map((rule, index) => rule -> s"temporalRules[$index]")

  lazy val positionedDiagrams: List[(Diagram, String)] =
    domains.zipWithIndex.flatMap((domain, domainIndex) =>
      domain.diagrams.zipWithIndex.map((diagram, index) =>
        diagram -> s"domains[$domainIndex].diagrams[$index]"
      )
    )

  lazy val positionedCases: List[(UseCase, String)] =
    def withSubcases(useCase: UseCase, path: String): List[(UseCase, String)] =
      (useCase -> path) :: useCase.subcases.zipWithIndex.flatMap((subcase, index) =>
        withSubcases(subcase, s"$path.subcases[$index]")
      )
    domains.zipWithIndex.flatMap((domain, domainIndex) =>
      domain.cases.zipWithIndex.flatMap((useCase, index) =>
        withSubcases(useCase, s"domains[$domainIndex].cases[$index]")
      )
    )

  private lazy val useCasePaths: Map[UseCase, String] =
    positionedCases.distinctBy(_._1).toMap

  /** The case's path, found by structural equality; the first one for two equal cases.
    *
    * Throws for a case this document does not hold.
    */
  def useCasePath(useCase: UseCase): String =
    useCasePaths.getOrElse(
      useCase,
      ContractDocument.undeclared(
        s"use case '${useCase.id}'",
        "the caller passed a case from another document"
      )
    )

  lazy val transitions: List[(Entity, Transition)] =
    model.entities.flatMap(entity =>
      entity.lifecycle.toList.flatMap(_.transitions).map(transition => entity -> transition)
    )

  private lazy val driversByTransition: Map[(String, String), List[UseCase.Command]] =
    commands
      .flatMap(command =>
        command.effects.toList.collect { case Effect.Transition(entityId, transitionId, _, _) =>
          (entityId, transitionId) -> command
        }
      )
      .groupMap(_._1)(_._2)

  def drivers(entityId: String, transitionId: String): List[UseCase.Command] =
    driversByTransition.getOrElse((entityId, transitionId), Nil)

  def isDriven(entityId: String, transitionId: String): Boolean =
    driversByTransition.contains((entityId, transitionId))

  private[cli] lazy val derivedProducts: List[DerivedProductSite] = DerivedProducts.all(this)

object ContractDocument:
  final val CurrentSchemaVersion = 13
  val Empty: ContractDocument =
    ContractDocument(CurrentSchemaVersion, None, ContractModel(), Nil, Nil, Nil)

  private[cli] def undeclared(subject: String, likelyCause: String): Nothing =
    throw IllegalStateException(s"$subject is not declared in this document: $likelyCause")

  private given Configuration = Configuration.default.withDefaults

  private final case class ContractDocumentWire(
      schemaVersion: Int,
      app: Option[NonBlankText],
      description: Option[NonBlankText],
      identity: Option[IdentityMode] = None,
      accessPolicy: Option[AccessPolicyDeclaration] = None,
      model: ContractModel,
      domains: List[Domain],
      temporalRules: List[ContractTemporalRule] = Nil,
      decisions: List[ContractDecision] = Nil
  ) derives ConfiguredCodec

  private def toWire(document: ContractDocument): ContractDocumentWire =
    ContractDocumentWire(
      document.schemaVersion,
      document.header.map(_.title),
      document.header.map(_.description),
      document.header.map(_.identity),
      document.accessPolicy,
      document.model,
      document.domains,
      document.temporalRules,
      document.decisions
    )

  private def fromWire(wire: ContractDocumentWire): Either[String, ContractDocument] =
    val header = (wire.app, wire.description, wire.identity) match
      case (None, None, None) => Right(None)
      case (Some(title), Some(description), Some(identity)) =>
        Right(Some(AppHeader(title, description, identity)))
      case _ =>
        Left(
          "the app header is all or nothing: give 'app', 'description' and 'identity' " +
            "together, or leave 'app' and 'description' null with no 'identity'"
        )
    header.map(
      ContractDocument(
        wire.schemaVersion,
        _,
        wire.model,
        wire.domains,
        wire.temporalRules,
        wire.decisions,
        wire.accessPolicy
      )
    )

  private val keysLeftOutWhenAbsent = Set("identity", "accessPolicy")

  given Encoder.AsObject[ContractDocument] =
    Encoder
      .AsObject[ContractDocumentWire]
      .contramapObject(toWire)
      .mapJsonObject(_.filter((key, value) => !keysLeftOutWhenAbsent(key) || !value.isNull))

  given Decoder[ContractDocument] =
    Decoder
      .instance { cursor =>
        keysLeftOutWhenAbsent.find(key => cursor.downField(key).focus.exists(_.isNull)) match
          case Some(key) =>
            Left(DecodingFailure(s"'$key' is left out when absent, never null", cursor.history))
          case None => Decoder[ContractDocumentWire].apply(cursor)
      }
      .emap(fromWire)

  /** A rule's only enforcement is addressed without an index. */
  def enforcementPath(rulePath: String, rule: Rule, index: Int): String =
    if rule.enforcement.length == 1 then s"$rulePath.enforcement"
    else s"$rulePath.enforcement[$index]"

/** Any requirement value kind but `qualitative`: a clause delivers nothing. */
opaque type DeliverableKind <: RequirementValue.Kind = RequirementValue.Kind

object DeliverableKind:
  def from(kind: RequirementValue.Kind): Option[DeliverableKind] =
    Option.when(kind != RequirementValue.Kind.Qualitative)(kind)

  val values: List[DeliverableKind] = RequirementValue.Kind.values.toList.flatMap(from)

opaque type DeliverableValue <: RequirementValue = RequirementValue

object DeliverableValue:
  def fieldsDecoder(kind: DeliverableKind): Decoder[DeliverableValue] =
    RequirementValue.fieldsDecoder(kind)

  private[cli] def unsafe(value: RequirementValue): DeliverableValue =
    require(
      DeliverableKind.from(value.kind).isDefined,
      s"a ${value.kind.wireName} value is not deliverable"
    )
    value

enum DecisionOutcome:
  case Delivers(value: DeliverableValue)
  case Dropped

object DecisionOutcome:
  enum Kind:
    case Delivers(valueKind: DeliverableKind)
    case Dropped

    def wireName: String = this match
      case Kind.Delivers(valueKind) => valueKind.wireName
      case Kind.Dropped => "dropped"

  object Kind:
    val values: List[Kind] = DeliverableKind.values.map(Delivers(_)) :+ Dropped

    given Encoder[Kind] = Encoder.encodeString.contramap(_.wireName)

    given Decoder[Kind] = CaseName.decoder(values)(_.wireName)

  given Encoder[DecisionOutcome] = Encoder.instance {
    case Delivers(value) => (value: RequirementValue).asJson
    case Dropped => Json.obj("kind" -> Kind.Dropped.asJson)
  }

  given Decoder[DecisionOutcome] = Decoder[Kind].at("kind").flatMap {
    case Kind.Delivers(valueKind) => DeliverableValue.fieldsDecoder(valueKind).map(Delivers.apply)
    case Kind.Dropped => Decoder.const(Dropped)
  }

enum ContractDecision:
  def id: String

  case Deviation(
      id: String,
      satisfies: NonEmptyList[RequirementId],
      chosen: DecisionOutcome,
      reason: NonBlankText
  )
  case Resolution(
      id: String,
      satisfies: List[RequirementId],
      question: NonBlankText,
      answer: NonBlankText
  )

  def kind: ContractDecision.Kind = this match
    case _: Deviation => ContractDecision.Kind.Deviation
    case _: Resolution => ContractDecision.Kind.Resolution

object ContractDecision:
  enum Kind extends KebabWireName:
    case Deviation, Resolution

  object Kind extends KebabWireNameCodecs[Kind]

  given Encoder[ContractDecision] = Encoder.instance {
    case decision @ Deviation(id, satisfies, chosen, reason) =>
      Json.obj(
        "kind" -> decision.kind.asJson,
        "id" -> id.asJson,
        "satisfies" -> satisfies.toList.asJson,
        "chosen" -> chosen.asJson,
        "reason" -> reason.asJson
      )
    case decision @ Resolution(id, satisfies, question, answer) =>
      val traceability =
        if satisfies.isEmpty then Nil else List("satisfies" -> satisfies.asJson)
      Json.obj(
        List("kind" -> decision.kind.asJson, "id" -> id.asJson) ++ traceability ++
          List("question" -> question.asJson, "answer" -> answer.asJson)*
      )
  }

  given Decoder[ContractDecision] = Decoder.instance { cursor =>
    cursor.get[Kind]("kind").flatMap {
      case Kind.Deviation =>
        for
          id <- cursor.get[String]("id")
          satisfies <- cursor
            .get[List[RequirementId]]("satisfies")
            .flatMap(requirements =>
              NonEmptyList
                .fromList(requirements)
                .toRight(
                  DecodingFailure(
                    "a deviation deviates from at least one requirement, " +
                      "so its 'satisfies' cannot be empty",
                    cursor.history
                  )
                )
            )
          chosen <- cursor.get[DecisionOutcome]("chosen")
          reason <- cursor.get[NonBlankText]("reason")
        yield Deviation(id, satisfies, chosen, reason)
      case Kind.Resolution =>
        for
          id <- cursor.get[String]("id")
          satisfies <- cursor.getOrElse[List[RequirementId]]("satisfies")(Nil)
          question <- cursor.get[NonBlankText]("question")
          answer <- cursor.get[NonBlankText]("answer")
        yield Resolution(id, satisfies, question, answer)
    }
  }

enum IdentityMode extends KebabWireName:
  case PublicOnly, LoggedIn, Mixed

object IdentityMode extends KebabWireNameCodecs[IdentityMode]

final case class AppHeader(
    title: NonBlankText,
    description: NonBlankText,
    identity: IdentityMode
)

final case class ContractModel(
    entities: List[Entity] = Nil,
    enums: List[ContractEnum] = Nil,
    roles: List[Role] = Nil
) derives Codec.AsObject

final case class Entity(
    id: String,
    title: String,
    ref: String,
    description: String,
    fields: List[Field] = Nil,
    unique: List[UniqueConstraint] = Nil,
    ownership: Option[Ownership] = None,
    visibility: Visibility,
    boundedness: Boundedness = Boundedness.Bounded,
    lifecycle: Option[Lifecycle] = None,
    recordKind: RecordKind = RecordKind.CurrentState,
    durability: Durability = Durability.Durable,
    satisfies: List[RequirementId] = Nil
) derives ConfiguredCodec:
  def callerSuppliedFields: List[Field] =
    fields.filterNot(field => ownership.exists(_.ownerField == field.name))

object Entity:
  /** Decoder defaults must match the validated JSON Schema defaults. */
  given Configuration = Configuration.default.withDefaults

enum RecordKind extends KebabWireName:
  case CurrentState, ImmutableRecord, LifecycleRecord

object RecordKind extends KebabWireNameCodecs[RecordKind]

enum Durability extends KebabWireName:
  case Durable, Ephemeral

object Durability extends KebabWireNameCodecs[Durability]

enum ContractOnDelete extends KebabWireName:
  case Restrict, Cascade, Nullify

object ContractOnDelete extends KebabWireNameCodecs[ContractOnDelete]

final case class CapturedField(source: String, target: String) derives Codec.AsObject

enum ReferenceSemantics:
  def onDelete: ContractOnDelete

  case Identity(onDelete: ContractOnDelete = ContractOnDelete.Restrict)
  case Capture(
      capturedFields: NonEmptyList[CapturedField],
      onDelete: ContractOnDelete = ContractOnDelete.Restrict
  )

  def kind: ReferenceSemantics.Kind = this match
    case _: Identity => ReferenceSemantics.Kind.Identity
    case _: Capture => ReferenceSemantics.Kind.Capture

object ReferenceSemantics:
  enum Kind extends KebabWireName:
    case Identity, Capture

  object Kind extends KebabWireNameCodecs[Kind]

  given Encoder[ReferenceSemantics] = Encoder.instance { semantics =>
    val capturedFields = semantics match
      case _: Identity => List.empty[CapturedField]
      case capture: Capture => capture.capturedFields.toList
    Json.obj(
      "kind" -> semantics.kind.asJson,
      "onDelete" -> semantics.onDelete.asJson,
      "capturedFields" -> capturedFields.asJson
    )
  }

  given Decoder[ReferenceSemantics] = Decoder.instance { cursor =>
    for
      kind <- cursor.get[Kind]("kind")
      onDelete <- cursor.get[ContractOnDelete]("onDelete")
      captures <- cursor.get[List[CapturedField]]("capturedFields")
      semantics <- (kind, NonEmptyList.fromList(captures)) match
        case (Kind.Identity, None) => Right(Identity(onDelete))
        case (Kind.Capture, Some(capturedFields)) => Right(Capture(capturedFields, onDelete))
        case (Kind.Identity, Some(_)) =>
          Left(DecodingFailure("an identity reference captures no fields", cursor.history))
        case (Kind.Capture, None) =>
          Left(DecodingFailure("a capture reference captures at least one field", cursor.history))
    yield semantics
  }

/** An operation argument: a value field, or a command's patch of one entity row. */
sealed trait Argument:
  def name: String
  def label: String
  def description: Option[String]
  def satisfies: List[RequirementId]

object Argument:
  given Encoder[Argument] = Encoder.instance {
    case field: Field => field.asJson
    case patch: PatchArgument => patch.asJson
  }

  given Decoder[Argument] = Decoder.instance { cursor =>
    cursor.downField("type").get[Option[String]]("kind").flatMap {
      case Some(PatchOf.Kind) => cursor.as[PatchArgument]
      case _ => cursor.as[Field]
    }
  }

final case class Field(
    name: String,
    label: String,
    `type`: ValueShape,
    required: Boolean = true,
    description: Option[String] = None,
    default: Option[Json] = None,
    referenceSemantics: Option[ReferenceSemantics] = None,
    satisfies: List[RequirementId] = Nil
) extends Argument derives ConfiguredCodec

object Field:
  given Configuration = Configuration.default.withDefaults

/** An edit of `fields` of one `entity` row: `Patch[<shape>]` in Scala. */
final case class PatchOf(entity: String, shape: String, fields: NonEmptyList[String])

object PatchOf:
  private[model] val Kind = "patch"

  given Encoder[PatchOf] = Encoder.instance(patch =>
    Json.obj(
      "kind" -> Kind.asJson,
      "entity" -> patch.entity.asJson,
      "shape" -> patch.shape.asJson,
      "fields" -> patch.fields.asJson
    )
  )

  given Decoder[PatchOf] = Decoder.instance { cursor =>
    cursor.get[String]("kind").flatMap {
      case Kind =>
        for
          entity <- cursor.get[String]("entity")
          shape <- cursor.get[String]("shape")
          fields <- cursor.get[NonEmptyList[String]]("fields")
        yield PatchOf(entity, shape, fields)
      case other => Left(DecodingFailure(s"a patch has kind '$Kind', got '$other'", cursor.history))
    }
  }

/** A command argument that edits one entity row; always required, with no default. */
final case class PatchArgument(
    name: String,
    label: String,
    patch: PatchOf,
    description: Option[String] = None,
    satisfies: List[RequirementId] = Nil
) extends Argument

object PatchArgument:
  private given Configuration = Configuration.default.withDefaults

  private final case class Wire(
      name: String,
      label: String,
      `type`: PatchOf,
      required: Boolean = true,
      description: Option[String] = None,
      default: Option[Json] = None,
      referenceSemantics: Option[ReferenceSemantics] = None,
      satisfies: List[RequirementId] = Nil
  ) derives ConfiguredCodec

  given Encoder.AsObject[PatchArgument] = Encoder
    .AsObject[Wire]
    .contramapObject(argument =>
      Wire(
        argument.name,
        argument.label,
        argument.patch,
        description = argument.description,
        satisfies = argument.satisfies
      )
    )

  given Decoder[PatchArgument] = Decoder[Wire].emap { wire =>
    val problem =
      if !wire.required then Some("is always required")
      else if wire.default.nonEmpty then Some("has no default")
      else if wire.referenceSemantics.nonEmpty then Some("has no referenceSemantics")
      else None
    problem
      .map(rule => s"patch argument '${wire.name}' $rule")
      .toLeft(PatchArgument(wire.name, wire.label, wire.`type`, wire.description, wire.satisfies))
  }

final case class ContractEnum(
    id: String,
    title: String,
    ref: String,
    description: String,
    values: NonEmptyList[EnumValue]
) derives Codec.AsObject

final case class EnumValue(id: String, title: String, ref: String, description: String)
    derives Codec.AsObject

final case class Role(id: String, title: String, scope: String, description: String)
    derives Codec.AsObject:
  /** The permission of the `AppScope` case the scope names. */
  def permission: PermissionScope = PermissionScope(CaseName.fromKebab(scope))

final case class UniqueConstraint(fields: NonEmptyList[String], normalized: Boolean = false)
    derives ConfiguredCodec

object UniqueConstraint:
  given Configuration = Configuration.default.withDefaults

final case class Ownership(ownerField: String) derives Codec.AsObject

/** Framework-owned entities that apps may reference without declaring. */
enum SystemEntity(val id: String, val ref: String):
  case User extends SystemEntity("user", "User")

object SystemEntity:
  def isSystemEntityId(entityId: String): Boolean = values.exists(_.id == entityId)

  def isSystemEntityRef(entityRef: String): Boolean = values.exists(_.ref == entityRef)

enum Visibility:
  case Public, Authenticated, Owner, Hidden
  case Custom(rule: String)

  def kind: Visibility.Kind = this match
    case Public => Visibility.Kind.Public
    case Authenticated => Visibility.Kind.Authenticated
    case Owner => Visibility.Kind.Owner
    case Hidden => Visibility.Kind.Hidden
    case _: Custom => Visibility.Kind.Custom

object Visibility:
  enum Kind extends KebabWireName:
    case Public, Authenticated, Owner, Hidden, Custom

  object Kind extends KebabWireNameCodecs[Kind]

  given Encoder[Visibility] = Encoder.instance { visibility =>
    val properties = visibility match
      case Public | Authenticated | Owner | Hidden => Json.obj()
      case Custom(rule) => Json.obj("rule" -> rule.asJson)
    Json.obj("kind" -> visibility.kind.asJson).deepMerge(properties)
  }
  given Decoder[Visibility] = Decoder.instance { c =>
    c.get[Kind]("kind").flatMap {
      case Kind.Public => Right(Public)
      case Kind.Authenticated => Right(Authenticated)
      case Kind.Owner => Right(Owner)
      case Kind.Hidden => Right(Hidden)
      case Kind.Custom => c.get[String]("rule").map(Custom.apply)
    }
  }

enum Boundedness extends KebabWireName:
  case Bounded, Unbounded

object Boundedness extends KebabWireNameCodecs[Boundedness]

final case class Lifecycle(
    field: String,
    `enum`: String,
    initial: String,
    transitions: List[Transition],
    deletableFrom: Option[NonEmptyList[String]] = None
) derives Codec.AsObject:
  def deletableStates: List[String] = deletableFrom.fold(Nil)(_.toList)

final case class Transition(
    id: String,
    from: NonEmptyList[String],
    to: String,
    ref: String,
    access: Access = Access.Authenticated,
    rules: List[String] = Nil,
    facts: List[TransitionFact] = Nil,
    title: Option[NonBlankText] = None
) derives ConfiguredCodec

object Transition:
  given Configuration = Configuration.default.withDefaults

final case class TransitionFact(
    entity: String,
    subjectField: String,
    fromField: Option[String] = None,
    toField: Option[String] = None
) derives Codec.AsObject

/** A numeric field accepts a range, an allowed-value set, or any value. */
enum NumericDomain:
  case Unbounded
  case Range(min: Option[Long], max: Option[Long])
  case Allowed(values: AllowedValueSet)

object NumericDomain:
  def range(min: Option[Long], max: Option[Long]): NumericDomain =
    if min.isEmpty && max.isEmpty then Unbounded else Range(min, max)

  def encode(domain: NumericDomain): Json = domain match
    case Unbounded => Json.obj()
    case Range(min, max) =>
      Json.obj("min" -> min.asJson, "max" -> max.asJson).dropNullValues
    case Allowed(values) => Json.obj("allowedValues" -> values.asJson)

  /** Reject ambiguous shapes that specify both bounds and allowed values. */
  def decode(cursor: HCursor): Decoder.Result[NumericDomain] =
    for
      min <- cursor.get[Option[Long]]("min")
      max <- cursor.get[Option[Long]]("max")
      allowed <- cursor.get[Option[AllowedValueSet]]("allowedValues")
      domain <- (allowed, min.orElse(max)) match
        case (Some(_), Some(_)) =>
          Left(
            DecodingFailure(
              "a value shape carries either min/max or allowedValues, never both",
              cursor.history
            )
          )
        case (Some(values), scala.None) => Right(Allowed(values))
        case (scala.None, _) => Right(range(min, max))
    yield domain

opaque type CurrencyCode = String

object CurrencyCode:
  def parse(raw: String): Either[String, CurrencyCode] =
    Either.cond(
      raw.length == 3 && raw.forall(letter => letter >= 'A' && letter <= 'Z'),
      raw,
      s"a currency is three uppercase letters such as 'BRL', got '$raw'"
    )

  extension (code: CurrencyCode) def value: String = code

  given Encoder[CurrencyCode] = Encoder.encodeString.contramap(_.value)
  given Decoder[CurrencyCode] = Decoder.decodeString.emap(parse)

sealed trait ValueShape:
  def kind: ValueShape.Kind

object ValueShape:
  enum Kind extends KebabWireName:
    case Text, Integer, Decimal, Money, Duration, Boolean, Date, Month, Week, Timeofday, Datetime,
      DatetimeInterval, DateInterval, MonthInterval, TimeofdayInterval, File, FileContent,
      Reference, Enum, List, Object, Json

  object Kind extends KebabWireNameCodecs[Kind]

  final case class Text(
      format: TextFormatKind = TextFormatKind.Plain,
      minLength: Option[Int] = None,
      maxLength: Option[Int] = None,
      multiline: Boolean = false
  ) extends ValueShape:
    val kind = Kind.Text
  final case class Integer(domain: NumericDomain = NumericDomain.Unbounded) extends ValueShape:
    val kind = Kind.Integer
  final case class Decimal(
      min: Option[BigDecimal] = None,
      max: Option[BigDecimal] = None,
      scale: Option[Int] = None
  ) extends ValueShape:
    val kind = Kind.Decimal
  final case class Money(
      currency: CurrencyCode,
      minCents: Option[Long] = None,
      maxCents: Option[Long] = None
  ) extends ValueShape:
    val kind = Kind.Money

  /** `unit` is what the bounds count and the Coder's hint for the page; the value has none. */
  final case class Duration(unit: TimeUnit, domain: NumericDomain = NumericDomain.Unbounded)
      extends ValueShape:
    val kind = Kind.Duration
  case object Bool extends ValueShape:
    val kind = Kind.Boolean
  case object Date extends ValueShape:
    val kind = Kind.Date
  case object Month extends ValueShape:
    val kind = Kind.Month
  case object Week extends ValueShape:
    val kind = Kind.Week
  case object TimeOfDay extends ValueShape:
    val kind = Kind.Timeofday
  case object DateTime extends ValueShape:
    val kind = Kind.Datetime
  case object DateTimeInterval extends ValueShape:
    val kind = Kind.DatetimeInterval
  final case class DateInterval(end: IntervalEnd) extends ValueShape:
    val kind = Kind.DateInterval
  final case class MonthInterval(end: IntervalEnd) extends ValueShape:
    val kind = Kind.MonthInterval
  case object TimeOfDayInterval extends ValueShape:
    val kind = Kind.TimeofdayInterval

  /** A file the app already stores. */
  case object File extends ValueShape:
    val kind = Kind.File

  /** The bytes a person sends with a command, not yet stored. */
  case object FileContent extends ValueShape:
    val kind = Kind.FileContent
  final case class Reference(entity: String) extends ValueShape:
    val kind = Kind.Reference
  final case class EnumRef(`enum`: String) extends ValueShape:
    val kind = Kind.Enum
  final case class ListOf(
      items: ValueShape,
      minItems: Option[Int] = None,
      maxItems: Option[Int] = None
  ) extends ValueShape:
    val kind = Kind.List
  final case class ObjectOf(fields: List[Field]) extends ValueShape:
    val kind = Kind.Object
  final case class JsonValue(description: Option[String] = None) extends ValueShape:
    val kind = Kind.Json

  given Encoder[ValueShape] = Encoder.instance { shape =>
    val properties = shape match
      case v: Text =>
        Json.obj(
          "format" -> v.format.asJson,
          "minLength" -> v.minLength.asJson,
          "maxLength" -> v.maxLength.asJson,
          "multiline" -> v.multiline.asJson
        )
      case v: Integer => NumericDomain.encode(v.domain)
      case v: Decimal =>
        Json.obj("min" -> v.min.asJson, "max" -> v.max.asJson, "scale" -> v.scale.asJson)
      case v: Money =>
        Json.obj(
          "currency" -> v.currency.asJson,
          "minCents" -> v.minCents.asJson,
          "maxCents" -> v.maxCents.asJson
        )
      case v: Duration =>
        Json.obj("unit" -> v.unit.asJson).deepMerge(NumericDomain.encode(v.domain))
      case v: DateInterval => Json.obj("end" -> v.end.asJson)
      case v: MonthInterval => Json.obj("end" -> v.end.asJson)
      case Bool | Date | Month | Week | TimeOfDay | DateTime | DateTimeInterval |
          TimeOfDayInterval | File | FileContent =>
        Json.obj()
      case v: Reference => Json.obj("entity" -> v.entity.asJson)
      case v: EnumRef => Json.obj("enum" -> v.`enum`.asJson)
      case v: ListOf =>
        Json.obj(
          "items" -> v.items.asJson,
          "minItems" -> v.minItems.asJson,
          "maxItems" -> v.maxItems.asJson
        )
      case v: ObjectOf => Json.obj("fields" -> v.fields.asJson)
      case v: JsonValue => Json.obj("description" -> v.description.asJson)
    Json.obj("kind" -> shape.kind.asJson).deepMerge(properties.dropNullValues)
  }

  given Decoder[ValueShape] = Decoder.instance { c =>
    c.get[Kind]("kind").flatMap {
      case Kind.Text =>
        for
          format <- c.getOrElse[TextFormatKind]("format")(TextFormatKind.Plain)
          min <- c.get[Option[Int]]("minLength")
          max <- c.get[Option[Int]]("maxLength")
          multiline <- c.getOrElse[Boolean]("multiline")(false)
        yield Text(format, min, max, multiline)
      case Kind.Integer => NumericDomain.decode(c).map(Integer.apply)
      case Kind.Decimal =>
        (
          c.get[Option[BigDecimal]]("min"),
          c.get[Option[BigDecimal]]("max"),
          c.get[Option[Int]]("scale")
        ).mapN(Decimal.apply)
      case Kind.Money =>
        (
          c.get[CurrencyCode]("currency"),
          c.get[Option[Long]]("minCents"),
          c.get[Option[Long]]("maxCents")
        ).mapN(Money.apply)
      case Kind.Duration =>
        for
          unit <- c.getOrElse[TimeUnit]("unit")(TimeUnit.Minutes)
          domain <- NumericDomain.decode(c)
        yield Duration(unit, domain)
      case Kind.Boolean => Right(Bool)
      case Kind.Date => Right(Date)
      case Kind.Month => Right(Month)
      case Kind.Week => Right(Week)
      case Kind.Timeofday => Right(TimeOfDay)
      case Kind.Datetime => Right(DateTime)
      case Kind.DatetimeInterval => Right(DateTimeInterval)
      case Kind.DateInterval => c.get[IntervalEnd]("end").map(DateInterval.apply)
      case Kind.MonthInterval => c.get[IntervalEnd]("end").map(MonthInterval.apply)
      case Kind.TimeofdayInterval => Right(TimeOfDayInterval)
      case Kind.File => Right(File)
      case Kind.FileContent => Right(FileContent)
      case Kind.Reference => c.get[String]("entity").map(Reference.apply)
      case Kind.Enum => c.get[String]("enum").map(EnumRef.apply)
      case Kind.List =>
        (c.get[ValueShape]("items"), c.get[Option[Int]]("minItems"), c.get[Option[Int]]("maxItems"))
          .mapN(ListOf.apply)
      case Kind.Object => c.get[List[Field]]("fields").map(ObjectOf.apply)
      case Kind.Json => c.get[Option[String]]("description").map(JsonValue.apply)
    }
  }

  extension [A, B, C](triple: (Decoder.Result[A], Decoder.Result[B], Decoder.Result[C]))
    private def mapN[D](f: (A, B, C) => D): Decoder.Result[D] = for
      a <- triple._1
      b <- triple._2
      c <- triple._3
    yield f(a, b, c)

/** Each variant holds only the fields its `type` may fill. */
sealed trait UseCase:
  def id: String
  def title: String
  def ref: String
  def description: Option[String]
  def precondition: Option[String]
  def postcondition: Option[String]
  def access: Access
  def rules: List[String]
  def subcases: List[UseCase]
  def satisfies: List[RequirementId]
  def useCaseType: UseCase.Type

object UseCase:
  /** Decoder defaults must match the validated JSON Schema defaults. */
  given Configuration = Configuration.default.withDefaults

  sealed trait Operation extends UseCase:
    def args: List[Argument]
    def kind: OperationKind
    def useCaseType: Type = kind.useCaseType

  final case class Command(
      id: String,
      title: String,
      ref: String,
      effects: NonEmptyList[Effect],
      description: Option[String] = None,
      precondition: Option[String] = None,
      postcondition: Option[String] = None,
      args: List[Argument] = Nil,
      access: Access = Access.Authenticated,
      schedule: Option[ScheduleMechanism] = None,
      rules: List[String] = Nil,
      subcases: List[UseCase] = Nil,
      satisfies: List[RequirementId] = Nil
  ) extends Operation:
    def kind: OperationKind = OperationKind.Command

    /** Each patch argument with its index in `args`. */
    def patchArguments: List[(PatchArgument, Int)] =
      args.zipWithIndex.collect { case (patch: PatchArgument, index) => patch -> index }

  /** A read with a typed result, which a navigation names in its `uses`. */
  sealed trait Query extends Operation:
    def result: ValueShape

  final case class ExternalQuery(
      id: String,
      title: String,
      ref: String,
      result: ValueShape,
      description: Option[String] = None,
      precondition: Option[String] = None,
      postcondition: Option[String] = None,
      args: List[Field] = Nil,
      access: Access = Access.Authenticated,
      rules: List[String] = Nil,
      subcases: List[UseCase] = Nil,
      satisfies: List[RequirementId] = Nil
  ) extends Query:
    def kind: OperationKind = OperationKind.ExternalQuery

  final case class LiveQuery(
      id: String,
      title: String,
      ref: String,
      result: ValueShape,
      description: Option[String] = None,
      precondition: Option[String] = None,
      postcondition: Option[String] = None,
      args: List[Field] = Nil,
      access: Access = Access.Authenticated,
      rules: List[String] = Nil,
      subcases: List[UseCase] = Nil,
      satisfies: List[RequirementId] = Nil
  ) extends Query:
    def kind: OperationKind = OperationKind.LiveQuery

  final case class Navigation(
      id: String,
      title: String,
      ref: String,
      route: String,
      description: Option[String] = None,
      precondition: Option[String] = None,
      postcondition: Option[String] = None,
      access: PageAccess = Access.Authenticated,
      shows: List[String] = Nil,
      triggers: List[String] = Nil,
      uses: List[String] = Nil,
      rules: List[String] = Nil,
      subcases: List[UseCase] = Nil,
      satisfies: List[RequirementId] = Nil
  ) extends UseCase:
    def useCaseType: Type = Type.Navigation

  // Variant codecs omit `type`; only the UseCase codec owns the discriminant.
  private given Codec.AsObject[Command] = ConfiguredCodec.derived
  private given Codec.AsObject[ExternalQuery] = ConfiguredCodec.derived
  private given Codec.AsObject[LiveQuery] = ConfiguredCodec.derived
  private given Codec.AsObject[Navigation] = ConfiguredCodec.derived

  enum Type extends KebabWireName:
    case Command, ExternalQuery, LiveQuery, Navigation

  object Type extends KebabWireNameCodecs[Type]

  given Encoder[UseCase] = Encoder.instance { useCase =>
    val fields = useCase match
      case command: Command => command.asJson
      case query: ExternalQuery => query.asJson
      case query: LiveQuery => query.asJson
      case navigation: Navigation => navigation.asJson
    fields.mapObject(("type" -> useCase.useCaseType.asJson) +: _)
  }

  given Decoder[UseCase] = Decoder.instance { cursor =>
    cursor.get[Type]("type").flatMap {
      case Type.Command => cursor.as[Command]
      case Type.ExternalQuery => cursor.as[ExternalQuery]
      case Type.LiveQuery => cursor.as[LiveQuery]
      case Type.Navigation => cursor.as[Navigation]
    }
  }

enum ScheduleMechanism extends KebabWireName:
  case Delayed, Cron, TemporalRule, None

object ScheduleMechanism extends KebabWireNameCodecs[ScheduleMechanism]

enum TemporalConditionOperator extends KebabWireName:
  case Equals, NotEquals

object TemporalConditionOperator extends KebabWireNameCodecs[TemporalConditionOperator]

final case class TemporalCondition(
    field: String,
    operator: TemporalConditionOperator,
    state: String
) derives Codec.AsObject

enum TemporalUnit extends CountedUnit:
  case Milliseconds, Seconds, Minutes, Hours, Days

object TemporalUnit extends KebabWireNameCodecs[TemporalUnit]:
  def millis(unit: TemporalUnit): Long = unit match
    case Milliseconds => 1L
    case Seconds => 1000L
    case Minutes => 60_000L
    case Hours => 3_600_000L
    case Days => 86_400_000L

  def nanos(unit: TemporalUnit): Long = unit match
    case Milliseconds => 1_000_000L
    case Seconds => 1_000_000_000L
    case Minutes => 60_000_000_000L
    case Hours => 3_600_000_000_000L
    case Days => 86_400_000_000_000L

  /** Maximum whole-unit amount accepted by Scala's FiniteDuration syntax. */
  def maxFiniteAmount(unit: TemporalUnit): Long = Long.MaxValue / nanos(unit)

enum TemporalDirection extends KebabWireName:
  case Before, After

  def opposite: TemporalDirection = this match
    case Before => After
    case After => Before

  def signed(millis: Long): Long = this match
    case Before => -millis
    case After => millis

  def prose: String = this match
    case Before => "before"
    case After => "after"

object TemporalDirection extends KebabWireNameCodecs[TemporalDirection]

enum TemporalOffset:
  case At
  case Shifted(direction: TemporalDirection, span: TemporalSpan)

  def kind: TemporalOffset.Kind = this match
    case At => TemporalOffset.Kind.At
    case Shifted(direction, _) => TemporalOffset.Kind.Shifted(direction)

enum TemporalOffsetError:
  case Overflow

object TemporalOffset:
  enum Kind:
    case At
    case Shifted(direction: TemporalDirection)

    def wireName: String = this match
      case Kind.At => "at"
      case Kind.Shifted(direction) => direction.wireName

  object Kind:
    val values: List[Kind] = At :: TemporalDirection.values.toList.map(Shifted(_))

    given Encoder[Kind] = Encoder.encodeString.contramap(_.wireName)

    given Decoder[Kind] = CaseName.decoder(values)(_.wireName)

  given Encoder[TemporalOffset] = Encoder.instance { offset =>
    val spanFields = offset match
      case At => Nil
      case Shifted(_, span) => List("amount" -> span.amount.asJson, "unit" -> span.unit.asJson)
    Json.fromFields(("kind" -> offset.kind.asJson) :: spanFields)
  }

  given Decoder[TemporalOffset] = Decoder[Kind].at("kind").flatMap {
    case Kind.At => Decoder.const(At)
    case Kind.Shifted(direction) => Decoder.instance(decodedSpan(_).map(Shifted(direction, _)))
  }

  /** Signed milliseconds; total because a span's milliseconds fit a Long. */
  def millis(offset: TemporalOffset): Long = offset match
    case At => 0L
    case Shifted(direction, span) => direction.signed(span.millis)

  def add(left: Long, right: Long): Either[TemporalOffsetError, Long] =
    try Right(Math.addExact(left, right))
    catch case _: ArithmeticException => Left(TemporalOffsetError.Overflow)

  private def decodedSpan(c: HCursor): Decoder.Result[TemporalSpan] =
    (c.get[Long]("amount"), c.get[TemporalUnit]("unit")).mapN((_, _)).flatMap { (amount, unit) =>
      TemporalSpan
        .of(amount, unit)
        .left
        .map(error => DecodingFailure(decodingMessage(error), c.downField("amount").history))
    }

  private def decodingMessage(error: TemporalSpanError): String = error match
    case TemporalSpanError.NotPositive(amount) =>
      s"temporal offset amount $amount is not positive"
    case TemporalSpanError.ExceedsFiniteDuration(amount, unit) =>
      s"temporal offset amount $amount ${unit.wireName} exceeds the finite duration maximum " +
        s"${TemporalUnit.maxFiniteAmount(unit)}"

  extension [A, B](pair: (Decoder.Result[A], Decoder.Result[B]))
    private def mapN[C](f: (A, B) => C): Decoder.Result[C] = for
      a <- pair._1
      b <- pair._2
    yield f(a, b)

final case class TemporalEmission(ref: String, description: Option[String] = None)
    derives Codec.AsObject

final case class ContractTemporalStep(
    key: String,
    title: String,
    description: Option[String] = None,
    offset: TemporalOffset,
    emits: NonEmptyList[TemporalEmission]
) derives Codec.AsObject

sealed trait TemporalAction:
  def kind: TemporalAction.Kind

object TemporalAction:
  enum Kind extends KebabWireName:
    case Emit, Escalate

  object Kind extends KebabWireNameCodecs[Kind]

  final case class Emit(emits: NonEmptyList[TemporalEmission]) extends TemporalAction:
    val kind = Kind.Emit
  final case class Escalate(steps: NonEmptyList[ContractTemporalStep]) extends TemporalAction:
    val kind = Kind.Escalate

  given Encoder[TemporalAction] = Encoder.instance { action =>
    val properties = action match
      case Emit(emits) => Json.obj("emits" -> emits.asJson)
      case Escalate(steps) => Json.obj("steps" -> steps.asJson)
    Json.obj("kind" -> action.kind.asJson).deepMerge(properties)
  }
  given Decoder[TemporalAction] = Decoder.instance { c =>
    c.get[Kind]("kind").flatMap {
      case Kind.Emit => c.get[NonEmptyList[TemporalEmission]]("emits").map(Emit.apply)
      case Kind.Escalate => c.get[NonEmptyList[ContractTemporalStep]]("steps").map(Escalate.apply)
    }
  }

  /** Defines timer behavior when its target instant is already past. */
enum AlreadyPast extends KebabWireName:
  case Skip, FireNow

object AlreadyPast extends KebabWireNameCodecs[AlreadyPast]

/** The instant a temporal rule or notice window counts from: a `datetime` field, or the `endpoint`
  * of a `datetime-interval` field. Renders as `startAt` or `period.start`.
  */
final case class TemporalAnchor(field: String, endpoint: Option[IntervalEndpoint] = None):
  override def toString: String =
    endpoint.fold(field)(end => s"$field.${TemporalAnchor.endpointName(end)}")

object TemporalAnchor:
  /** The endpoint's wire spelling, which is also its `DateTimeInterval` member: `start`, `end`. */
  def endpointName(endpoint: IntervalEndpoint): String = CaseName.kebab(endpoint.toString)

  private given Codec[IntervalEndpoint] = Codec.from(
    CaseName.decoder(IntervalEndpoint.values)(endpointName),
    Encoder.encodeString.contramap(endpointName)
  )

  given Decoder[TemporalAnchor] = Decoder.derived
  given Encoder.AsObject[TemporalAnchor] =
    Encoder.AsObject.derived[TemporalAnchor].mapJsonObject(_.filter((_, value) => !value.isNull))

final case class ContractTemporalRule(
    id: String,
    title: String,
    description: String,
    appliesTo: NonEmptyList[String],
    entity: String,
    key: String,
    anchor: TemporalAnchor,
    whenAlreadyPast: AlreadyPast,
    offset: TemporalOffset = TemporalOffset.At,
    conditions: List[TemporalCondition] = Nil,
    action: TemporalAction,
    satisfies: List[RequirementId] = Nil
) derives ConfiguredCodec

object ContractTemporalRule:
  given Configuration = Configuration.default.withDefaults

enum ScopeMode extends KebabWireName:
  case All, Any

object ScopeMode extends KebabWireNameCodecs[ScopeMode]

sealed trait Access:
  def kind: Access.Kind

  /** An access the scaffold writes as a literal `AccessRule`. */
  def isLiteral: Boolean = this match
    case Access.Public | Access.Authenticated | _: Access.Scoped => true
    case _: Access.Owner | _: Access.Custom => false

/** A page's access: never `owner`, which names an argument a page lacks. */
sealed trait PageAccess extends Access

object PageAccess:
  given Encoder[PageAccess] = Encoder[Access].contramap(identity)
  given Decoder[PageAccess] = Decoder[Access].emap {
    case pageAccess: PageAccess => Right(pageAccess)
    case _: Access.Owner =>
      Left("a navigation cannot have 'owner' access: it names an argument and a page has none")
  }

object Access:
  enum Kind extends KebabWireName:
    case Public, Authenticated, Scoped, Owner, Custom

  object Kind extends KebabWireNameCodecs[Kind]

  case object Public extends PageAccess:
    val kind = Kind.Public
  case object Authenticated extends PageAccess:
    val kind = Kind.Authenticated
  final case class Scoped(roles: NonEmptyList[String], mode: ScopeMode = ScopeMode.All)
      extends PageAccess:
    val kind = Kind.Scoped
  final case class Owner(argument: String, entity: String) extends Access:
    val kind = Kind.Owner
  final case class Custom(rule: String) extends PageAccess:
    val kind = Kind.Custom

  given Encoder[Access] = Encoder.instance { access =>
    val properties = access match
      case Public | Authenticated => Json.obj()
      case v: Scoped => Json.obj("roles" -> v.roles.asJson, "mode" -> v.mode.asJson)
      case v: Owner => Json.obj("argument" -> v.argument.asJson, "entity" -> v.entity.asJson)
      case v: Custom => Json.obj("rule" -> v.rule.asJson)
    Json.obj("kind" -> access.kind.asJson).deepMerge(properties)
  }
  given Decoder[Access] = Decoder.instance { c =>
    c.get[Kind]("kind").flatMap {
      case Kind.Public => Right(Public)
      case Kind.Authenticated => Right(Authenticated)
      case Kind.Scoped =>
        for
          roles <- c.get[NonEmptyList[String]]("roles")
          mode <- c.getOrElse[ScopeMode]("mode")(ScopeMode.All)
        yield Scoped(roles, mode)
      case Kind.Owner => (c.get[String]("argument"), c.get[String]("entity")).mapN(Owner.apply)
      case Kind.Custom => c.get[String]("rule").map(Custom.apply)
    }
  }

  extension [A, B](pair: (Decoder.Result[A], Decoder.Result[B]))
    private def mapN[C](f: (A, B) => C): Decoder.Result[C] = for
      a <- pair._1
      b <- pair._2
    yield f(a, b)

final case class Cardinality(min: Int = 1, max: Option[Int] = Some(1)) derives Codec.AsObject

sealed trait Effect:
  def kind: Effect.Kind
  def cardinality: Cardinality
  def satisfies: List[RequirementId]

  def writtenEntity: Option[String] = this match
    case effect: Effect.Create => Some(effect.entity)
    case effect: Effect.Update => Some(effect.entity)
    case effect: Effect.Delete => Some(effect.entity)
    case effect: Effect.Transition => Some(effect.entity)
    case _: Effect.EmitEvent | _: Effect.RequestEffect => None

object Effect:
  enum Kind extends KebabWireName:
    case Create, Update, Delete, Transition, EmitEvent, RequestEffect

  object Kind extends KebabWireNameCodecs[Kind]

  final case class Create(
      entity: String,
      state: Option[String] = None,
      cardinality: Cardinality = Cardinality(),
      satisfies: List[RequirementId] = Nil
  ) extends Effect:
    val kind = Kind.Create
  final case class Update(
      entity: String,
      fields: List[String] = Nil,
      state: Option[String] = None,
      cardinality: Cardinality = Cardinality(),
      satisfies: List[RequirementId] = Nil
  ) extends Effect:
    val kind = Kind.Update
  final case class Delete(
      entity: String,
      derivedCascade: Boolean = false,
      cardinality: Cardinality = Cardinality(),
      satisfies: List[RequirementId] = Nil
  ) extends Effect:
    val kind = Kind.Delete
  final case class Transition(
      entity: String,
      transition: String,
      cardinality: Cardinality = Cardinality(),
      satisfies: List[RequirementId] = Nil
  ) extends Effect:
    val kind = Kind.Transition
  final case class EmitEvent(
      ref: String,
      cardinality: Cardinality = Cardinality(),
      satisfies: List[RequirementId] = Nil
  ) extends Effect:
    val kind = Kind.EmitEvent
  final case class RequestEffect(
      ref: String,
      cardinality: Cardinality = Cardinality(),
      satisfies: List[RequirementId] = Nil,
      title: Option[NonBlankText] = None
  ) extends Effect:
    val kind = Kind.RequestEffect

  given Encoder[Effect] = Encoder.instance { effect =>
    val effectProperties = Json
      .obj("kind" -> effect.kind.asJson)
      .deepMerge(effect match
        case createEffect: Create =>
          Json
            .obj("entity" -> createEffect.entity.asJson, "state" -> createEffect.state.asJson)
            .dropNullValues
        case updateEffect: Update =>
          Json
            .obj(
              "entity" -> updateEffect.entity.asJson,
              "fields" -> updateEffect.fields.asJson,
              "state" -> updateEffect.state.asJson
            )
            .dropNullValues
        case deleteEffect: Delete =>
          Json.obj(
            "entity" -> deleteEffect.entity.asJson,
            "derivedCascade" -> deleteEffect.derivedCascade.asJson
          )
        case transitionEffect: Transition =>
          Json.obj(
            "entity" -> transitionEffect.entity.asJson,
            "transition" -> transitionEffect.transition.asJson
          )
        case emittedEvent: EmitEvent => Json.obj("ref" -> emittedEvent.ref.asJson)
        case requestedEffect: RequestEffect =>
          Json
            .obj("ref" -> requestedEffect.ref.asJson, "title" -> requestedEffect.title.asJson)
            .dropNullValues)
    val commonProperties =
      if effect.satisfies.isEmpty then Json.obj("cardinality" -> effect.cardinality.asJson)
      else
        Json.obj(
          "cardinality" -> effect.cardinality.asJson,
          "satisfies" -> effect.satisfies.asJson
        )
    effectProperties.deepMerge(commonProperties)
  }
  given Decoder[Effect] = Decoder.instance { cursor =>
    def cardinalityResult = cursor.getOrElse[Cardinality]("cardinality")(Cardinality())
    def satisfiesResult = cursor.getOrElse[List[RequirementId]]("satisfies")(Nil)
    cursor.get[Kind]("kind").flatMap {
      case Kind.Create =>
        for
          entity <- cursor.get[String]("entity")
          state <- cursor.get[Option[String]]("state")
          cardinality <- cardinalityResult
          satisfies <- satisfiesResult
        yield Create(entity, state, cardinality, satisfies)
      case Kind.Update =>
        for
          entity <- cursor.get[String]("entity")
          fields <- cursor.getOrElse[List[String]]("fields")(Nil)
          state <- cursor.get[Option[String]]("state")
          cardinality <- cardinalityResult
          satisfies <- satisfiesResult
        yield Update(entity, fields, state, cardinality, satisfies)
      case Kind.Delete =>
        for
          entity <- cursor.get[String]("entity")
          isDerivedCascade <- cursor.getOrElse[Boolean]("derivedCascade")(false)
          cardinality <- cardinalityResult
          satisfies <- satisfiesResult
        yield Delete(entity, isDerivedCascade, cardinality, satisfies)
      case Kind.Transition =>
        for
          entity <- cursor.get[String]("entity")
          transition <- cursor.get[String]("transition")
          cardinality <- cardinalityResult
          satisfies <- satisfiesResult
        yield Transition(entity, transition, cardinality, satisfies)
      case Kind.EmitEvent =>
        for
          ref <- cursor.get[String]("ref")
          cardinality <- cardinalityResult
          satisfies <- satisfiesResult
        yield EmitEvent(ref, cardinality, satisfies)
      case Kind.RequestEffect =>
        for
          ref <- cursor.get[String]("ref")
          cardinality <- cardinalityResult
          satisfies <- satisfiesResult
          title <- cursor.get[Option[NonBlankText]]("title")
        yield RequestEffect(ref, cardinality, satisfies, title)
    }
  }

enum RuleSeverity extends KebabWireName:
  case Blocking, Warning

object RuleSeverity extends KebabWireNameCodecs[RuleSeverity]

final case class TimeAmount(amount: Long, unit: TimeUnit) derives Codec.AsObject

enum ContractMutationVerb extends KebabWireName:
  case Create, Update, Delete

object ContractMutationVerb extends KebabWireNameCodecs[ContractMutationVerb]:
  given Ordering[ContractMutationVerb] = Ordering.by(_.ordinal)
  given Order[ContractMutationVerb] = Order.fromOrdering

sealed trait Enforcement:
  def kind: Enforcement.Kind

  /** Advisory enforcement has no rejection code. */
  def rejectionCode: Option[String] = this match
    case value: Enforcement.Validation => Some(value.code)
    case value: Enforcement.Invariant => Some(value.code)
    case value: Enforcement.WriteConstraint => Some(value.code)
    case value: Enforcement.Workflow => Some(value.code)
    case value: Enforcement.AccessRule => Some(value.code)
    case value: Enforcement.MinTimeBefore => Some(value.code)
    case Enforcement.Advisory => None

object Enforcement:
  enum Kind extends KebabWireName:
    case Validation, Invariant, WriteConstraint, Workflow, Access, MinTimeBefore, Advisory

  object Kind extends KebabWireNameCodecs[Kind]

  final case class Validation(code: String) extends Enforcement:
    val kind = Kind.Validation
  final case class Invariant(code: String, entities: List[String]) extends Enforcement:
    val kind = Kind.Invariant
  final case class WriteConstraint(
      code: String,
      entity: String,
      verbs: NonEmptySet[ContractMutationVerb],
      fields: List[String]
  ) extends Enforcement:
    val kind = Kind.WriteConstraint
  final case class Workflow(transition: String, code: String) extends Enforcement:
    val kind = Kind.Workflow
  final case class AccessRule(rule: String, code: String) extends Enforcement:
    val kind = Kind.Access

  /** The window includes the instant exactly atLeast before the anchor. */
  final case class MinTimeBefore(
      code: String,
      entity: String,
      anchor: TemporalAnchor,
      atLeast: TimeAmount
  ) extends Enforcement:
    val kind = Kind.MinTimeBefore

  case object Advisory extends Enforcement:
    val kind = Kind.Advisory

  given Encoder[Enforcement] = Encoder.instance { enforcement =>
    val properties = enforcement match
      case v: Validation => Json.obj("code" -> v.code.asJson)
      case v: Invariant => Json.obj("code" -> v.code.asJson, "entities" -> v.entities.asJson)
      case v: WriteConstraint =>
        Json.obj(
          "code" -> v.code.asJson,
          "entity" -> v.entity.asJson,
          "verbs" -> v.verbs.asJson,
          "fields" -> v.fields.asJson
        )
      case v: Workflow => Json.obj("transition" -> v.transition.asJson, "code" -> v.code.asJson)
      case v: AccessRule => Json.obj("rule" -> v.rule.asJson, "code" -> v.code.asJson)
      case v: MinTimeBefore =>
        Json.obj(
          "code" -> v.code.asJson,
          "entity" -> v.entity.asJson,
          "anchor" -> v.anchor.asJson,
          "atLeast" -> v.atLeast.asJson
        )
      case Advisory => Json.obj()
    Json.obj("kind" -> enforcement.kind.asJson).deepMerge(properties)
  }
  given Decoder[Enforcement] = Decoder.instance { c =>
    c.get[Kind]("kind").flatMap {
      case Kind.Validation => c.get[String]("code").map(Validation.apply)
      case Kind.Invariant =>
        for
          code <- c.get[String]("code")
          entities <- c.getOrElse[List[String]]("entities")(Nil)
        yield Invariant(code, entities)
      case Kind.WriteConstraint =>
        for
          code <- c.get[String]("code")
          entity <- c.get[String]("entity")
          verbList <- c.get[NonEmptyList[ContractMutationVerb]]("verbs")
          verbs <- Either.cond(
            verbList.distinct.length == verbList.length,
            verbList.toNes,
            DecodingFailure("a write constraint names each verb once", c.downField("verbs").history)
          )
          fields <- c.getOrElse[List[String]]("fields")(Nil)
        yield WriteConstraint(code, entity, verbs, fields)
      case Kind.Workflow =>
        (c.get[String]("transition"), c.get[String]("code")).mapN(Workflow.apply)
      case Kind.Access =>
        for
          rule <- c.get[String]("rule")
          code <- c.get[String]("code")
        yield AccessRule(rule, code)
      case Kind.MinTimeBefore =>
        for
          code <- c.get[String]("code")
          entity <- c.get[String]("entity")
          anchor <- c.get[TemporalAnchor]("anchor")
          atLeast <- c.get[TimeAmount]("atLeast")
        yield MinTimeBefore(code, entity, anchor, atLeast)
      case Kind.Advisory => Right(Advisory)
    }
  }

  extension [A, B](pair: (Decoder.Result[A], Decoder.Result[B]))
    private def mapN[C](f: (A, B) => C): Decoder.Result[C] = for
      a <- pair._1
      b <- pair._2
    yield f(a, b)

final case class Rule(
    id: String,
    title: String,
    description: Option[String],
    appliesTo: List[String],
    severity: RuleSeverity,
    enforcement: NonEmptyList[Enforcement],
    satisfies: List[RequirementId] = Nil
)

object Rule:
  def apply(
      id: String,
      title: String,
      description: Option[String],
      appliesTo: List[String],
      severity: RuleSeverity,
      enforcement: Enforcement
  ): Rule =
    new Rule(id, title, description, appliesTo, severity, NonEmptyList.one(enforcement), Nil)

  given Codec.AsObject[Rule] = Codec.AsObject.from(
    Decoder.instance { c =>
      val enforcementCursor = c.downField("enforcement")
      val decoded =
        if enforcementCursor.focus.exists(_.isArray) then
          enforcementCursor.as[NonEmptyList[Enforcement]]
        else enforcementCursor.as[Enforcement].map(NonEmptyList.one)
      for
        id <- c.get[String]("id")
        title <- c.get[String]("title")
        description <- c.get[Option[String]]("description")
        appliesTo <- c.getOrElse[List[String]]("appliesTo")(Nil)
        severity <- c.get[RuleSeverity]("severity")
        enforcement <- decoded
        satisfies <- c.getOrElse[List[RequirementId]]("satisfies")(Nil)
      yield Rule(id, title, description, appliesTo, severity, enforcement, satisfies)
    },
    Encoder.AsObject.instance { rule =>
      io.circe
        .JsonObject(
          "id" -> rule.id.asJson,
          "title" -> rule.title.asJson,
          "description" -> rule.description.asJson,
          "appliesTo" -> rule.appliesTo.asJson,
          "severity" -> rule.severity.asJson,
          "enforcement" ->
            (if rule.enforcement.length == 1 then rule.enforcement.head.asJson
             else rule.enforcement.asJson)
        )
        .deepMerge(
          if rule.satisfies.isEmpty then io.circe.JsonObject.empty
          else io.circe.JsonObject("satisfies" -> rule.satisfies.asJson)
        )
    }
  )

enum DiagramType extends KebabWireName:
  case StateMachine, Sequence, Flow

object DiagramType extends KebabWireNameCodecs[DiagramType]

final case class Diagram(
    id: String,
    `type`: DiagramType,
    title: String,
    description: Option[String],
    refs: List[String] = Nil,
    mermaid: String
) derives ConfiguredCodec

object Diagram:
  given Configuration = Configuration.default.withDefaults

final case class Domain(
    id: String,
    title: Option[String],
    description: Option[String],
    cases: List[UseCase],
    rules: List[Rule],
    diagrams: List[Diagram]
) derives Codec.AsObject
