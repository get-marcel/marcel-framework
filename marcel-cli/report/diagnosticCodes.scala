package marcel.cli.report

import io.circe.{Decoder, Encoder}
import marcel.cli.naming.*

/** A diagnostic code; its wire name is its case name in UPPER_SNAKE_CASE. A code is an error unless
  * its case declares itself a warning.
  */
sealed trait DiagnosticCode:
  def severity: Severity
  def wireName: String = CaseName.upperSnake(toString)

object DiagnosticCode:
  val all: List[DiagnosticCode] = List[Array[? <: DiagnosticCode]](
    ContractCode.values,
    DriftCode.values,
    InspectionCode.values,
    CompletenessCode.values,
    I18nCode.values,
    RequirementsCode.values,
    ToolCode.values
  ).flatMap(_.toList)

  given Encoder[DiagnosticCode] = encoder
  given Decoder[DiagnosticCode] = decoder(all)

  def encoder[Code <: DiagnosticCode]: Encoder[Code] = Encoder.encodeString.contramap(_.wireName)

  def decoder[Code <: DiagnosticCode](codes: Iterable[Code]): Decoder[Code] =
    CaseName.decoder(codes)(_.wireName)

/** What `contract validate` finds wrong with the contract itself. */
enum ContractCode(val severity: Severity = Severity.Error) extends DiagnosticCode:
  case AccessPolicyRequired, AppHeaderRequired, BlockingRuleNeedsEnforcement
  case CaptureFieldTypeMismatch, CommandInUses, ContractDecodeError
  case ContractFileMissing, ContractSchemaError, ContractSchemaMissing
  case CurrentStateCaptureForbidden, DerivedDtoNameCollision, DescriptionRequired
  case DuplicateArgument, DuplicateAuthorityRole, DuplicateCaptureTarget, DuplicateDecisionId
  case DuplicateDiagramId, DuplicateEffectTitle
  case DuplicateDomainId, DuplicateEntityId, DuplicateEntityRef, DuplicateEnumId, DuplicateEnumRef
  case DuplicateEnumValueId, DuplicateEnumValueRef, DuplicateField, DuplicateRoleId
  case DuplicateRuleId, DuplicateTemporalRuleId, DuplicateTemporalRuntimeKey
  case DuplicateTemporalStepKey, DuplicateTransitionId, DuplicateUseCaseId, DuplicateUseCaseRef
  case DurableRecordCascadeForbidden, DurableRecordDeleteForbidden, FilePlacementForbidden
  case IneffectivePeopleAuthority, InvalidCardinality, InvalidErrorCode, InvalidRange
  case LabelRequired
  case LifecycleDeleteStateRequired, LifecycleFieldTypeMismatch, LiveQueryWithoutPageEdge
  case MermaidRequired, PatchFieldNotEditable, PatchFieldNotUpdated, PatchShapeNameCollision
  case PatchWithoutUpdate
  case MinTimeBeforeAnchorTypeMismatch, OwnerArgumentTypeMismatch, OwnerEntityMismatch
  case OwnerFieldNotUserReference, PublicAccessRuleNotEnforced, QueryInTriggers
  case PublicOnlyAccessForbidden, PublicOnlyOwnershipForbidden, PublicOnlyRoleForbidden
  case PublicOnlySignUpForbidden, PublicOnlyVisibilityForbidden
  case RecordReferenceNullifyForbidden, RecordUpdateForbidden
  case ReferenceInsideObjectShape, ReferenceSemanticsOnNonReference, ReferenceSemanticsRequired
  case ReservedEntityId, ReservedEntityRef, RuleErrorNameCollision, RuleTargetRequired
  case ScheduleRequired, SubcaseDepthExceeded, SystemReferenceCaptureForbidden
  case SystemReferenceCascadeForbidden, TemporalAnchorTypeMismatch, TemporalConditionNotEnum
  case TemporalRuleDeclarationRequired, TemporalRuleDescriptionRequired
  case TemporalRuleScheduleMismatch, TemporalRuleTargetNotCommand, TemporalRuleTitleRequired
  case TemporalStepTitleRequired, TitleRequired, TransitionFactEdgeTypeMismatch
  case TransitionFactNotImmutable, TransitionFactSubjectMismatch, TransitionRefMismatch
  case TransitionRequiresLifecycleRecord, TransitionWithoutOwner
  case UnknownCaptureSource, UnknownCaptureTarget, UnknownCommandRef, UnknownDiagramRef
  case UnknownEntityRef, UnknownEnumRef, UnknownFieldRef, UnknownLifecycleField
  case UnknownOwnerArgument, UnknownOwnerField, UnknownQueryRef, UnknownRoleRef, UnknownRuleRef
  case UnknownStateRef, UnknownTemporalAnchorField, UnknownTemporalConditionField
  case UnknownTransitionRef, UnknownUseCaseRef
  case VisibilityRuleDescriptionRequired, VisibilityRuleNotAccess
  case QueryWithoutPageEdge extends ContractCode(Severity.Warning)
  case SecondAdmissionGate extends ContractCode(Severity.Warning)
  case UnsupportedFacet extends ContractCode(Severity.Warning)
  case UseCaseDescriptionRecommended extends ContractCode(Severity.Warning)

/** Drift between the contract, the compiled app and its generated files. */
enum DriftCode(val severity: Severity = Severity.Error) extends DiagnosticCode:
  case AccessMismatch, AccessPolicyMismatch, AmbiguousLifecycleDeclaration
  case ContractAccessOutOfSync
  case ContractPoliciesOutOfSync
  case DecorativePolicyOnOwnedTransition, DuplicateTemporalRuleDeclaration
  case DuplicateTransitionDoor, DuplicateWriteConstraintDeclaration, EntityBoundednessMismatch
  case EntityOwnershipMismatch, EntityUniqueMismatch, EntityVisibilityMismatch, EnumValuesMismatch
  case LifecycleAccessMismatch, LifecycleEnumMismatch, LifecycleFieldMismatch
  case LifecycleInitialMismatch, LifecycleTerminalMismatch, LifecycleTransitionsMismatch
  case ManagedCommentsOutOfSync, MissingContractObligationMarker, MissingEntityDeclaration
  case MissingEnumDeclaration, MissingHandler, MissingLifecycleDeclaration
  case MissingNavigationDeclaration, MissingOperationDeclaration, MissingQueryResultType
  case MissingRegistration, MissingTemporalRuleDeclaration, MissingTemporalRuleRegistration
  case MissingWriteConstraintDeclaration, MissingWriteConstraintRegistration
  case OperationKindMismatch, ParameterOrderMismatch, ParameterTypeMismatch
  case QueryResultTypeMismatch, RouteMismatch, RuleErrorsOutOfSync
  case SchemaMembershipMismatch
  case TemporalRuleAnchorMismatch, TemporalRuleOffsetMismatch, TemporalRuleWhenAlreadyPastMismatch
  case UninspectableAccessDeclaration, UninspectableAccessPolicy
  case UninspectableLifecycleDeclaration
  case UninspectableTemporalRuleDeclaration, UninspectableWriteConstraintDeclaration
  case UnownedEntityDeclaration, UnownedEnumDeclaration, UnownedExposedOperation
  case UnownedExposedTemporalRule, UnownedExposedWriteConstraint, UnownedLifecycleDeclaration
  case UnownedNavigationDeclaration, UnregisteredLifecycleDeclaration
  case WriteConstraintMetadataMismatch
  case ContractTestChecklist extends DriftCode(Severity.Warning)
  case ScaffoldEditUnsupported extends DriftCode(Severity.Warning)
  case UninspectableLifecycleAccess extends DriftCode(Severity.Warning)
  case UnownedOperationDeclaration extends DriftCode(Severity.Warning)
  case UnownedTemporalRuleDeclaration extends DriftCode(Severity.Warning)
  case UnownedWriteConstraintDeclaration extends DriftCode(Severity.Warning)

/** Rules read off the workspace code and tests, and its compile failures. */
enum InspectionCode(val severity: Severity = Severity.Error) extends DiagnosticCode:
  case AdversarialSuiteModified, ApiCardCompileFailed, AsyncSecretCapture, ContractCompileFailed
  case ContractSurfaceOutsideShared, DirectIoInHandler
  case EffectCallAsyncBoundary, EffectPortReceiverBypass, FrontendBoundaryViolation
  case FrontendHatchLeak, FrontendHatchPublicMember, FrontendStringUrl, PageCompileFailed
  case ProductionCapabilityBoundary
  case PublicPageRouteMismatch, PublicPagesNotConnected, PublicPagesUnreadable, StaticPageMismatch
  case ReservedFrameworkResource, SharedSourceOnOnePlatform
  case DirectDomainWriteOutsideService extends InspectionCode(Severity.Warning)

/** Contract elements the app declares but does not yet deliver. */
enum CompletenessCode(val severity: Severity = Severity.Error) extends DiagnosticCode:
  case PageShowsNoDeclaredEntity, PageStillScaffold
  case PureHandlerPersistsNothing, QueryNotConsumed, TestjsPlaceholderOnly, TriggerNotWired
  case PageShowsMissingEntity extends CompletenessCode(Severity.Warning)
  case PageUntested extends CompletenessCode(Severity.Warning)
  case TriggerWiredOutsidePage extends CompletenessCode(Severity.Warning)

/** Catalog and ContractTranslation coverage, shape and translator findings. */
enum I18nCode(val severity: Severity = Severity.Error) extends DiagnosticCode:
  case I18nAuthCopyUnknown, I18nDuplicateKey, I18nFileInvalid, I18nMissing
  case I18nPlaceholderMismatch, I18nShapeMismatch, TranslationMissing
  case I18nOrphan extends I18nCode(Severity.Warning)
  case I18nPending extends I18nCode(Severity.Warning)
  case I18nTranslationRejected extends I18nCode(Severity.Warning)
  case I18nTranslatorUnavailable extends I18nCode(Severity.Warning)
  case TranslationOrphan extends I18nCode(Severity.Warning)
  case TranslationPending extends I18nCode(Severity.Warning)

/** Structured requirements file shape; never compared with the contract. */
enum RequirementsCode(val severity: Severity = Severity.Error) extends DiagnosticCode:
  case DuplicateRequirementId, RequirementsDecodeError, RequirementsSchemaError
  case UnsupportedRequirementsVersion

/** The CLI itself could not finish. */
enum ToolCode(val severity: Severity = Severity.Error) extends DiagnosticCode:
  case ContractSchemaToolError, ContractToolError

object DriftCode:
  given Encoder[DriftCode] = DiagnosticCode.encoder
  given Decoder[DriftCode] = DiagnosticCode.decoder(values)
