package marcel.core

// Wire values are persisted: never change or remove one.
enum DefectCode(val wire: String):
  case InvalidArgs extends DefectCode(FrameworkErrors.InvalidArgs)
  case HandlerThrew extends DefectCode(FrameworkErrors.HandlerThrew)
  case QueryThrew extends DefectCode(FrameworkErrors.QueryThrew)
  case InternalEventDraft extends DefectCode(FrameworkErrors.InternalEventDraft)
  case ClientReqIdConflict extends DefectCode(FrameworkErrors.ClientReqIdConflict)
  case MissingSecret extends DefectCode(FrameworkErrors.MissingSecret)
  case FileUploadNotPerformed extends DefectCode(FrameworkErrors.FileUploadNotPerformed)
  case FileStorageMissing extends DefectCode(FrameworkErrors.FileStorageMissing)
  case ScopesWriteForbidden extends DefectCode(FrameworkErrors.ScopesWriteForbidden)
  case AppEventUnhandled extends DefectCode("APP_EVENT_UNHANDLED")
  case EffectHandlerUnregistered extends DefectCode("EFFECT_HANDLER_UNREGISTERED")
  case JobHandlerUnregistered extends DefectCode("JOB_HANDLER_UNREGISTERED")
  case EffectTypeReserved extends DefectCode("EFFECT_TYPE_RESERVED")
  case JobTypeReserved extends DefectCode("JOB_TYPE_RESERVED")
  case SensitiveArgsCodecMismatch extends DefectCode("SENSITIVE_ARGS_CODEC_MISMATCH")
  case ScheduledWriteTargetMissing extends DefectCode("SCHEDULED_WRITE_TARGET_MISSING")
  case AsyncWriteScopeDenied extends DefectCode("ASYNC_WRITE_SCOPE_DENIED")
  case EffectDeliveryModeMismatch extends DefectCode("EFFECT_DELIVERY_MODE_MISMATCH")
  case EffectDataModeMismatch extends DefectCode("EFFECT_DATA_MODE_MISMATCH")
  case JobDataModeMismatch extends DefectCode("JOB_DATA_MODE_MISMATCH")
  case UnverifiableEdit extends DefectCode("UNVERIFIABLE_EDIT")
  case UndeclaredConflictDecision extends DefectCode("UNDECLARED_ON_CONFLICT")
  case CaptureSourceFieldMissing extends DefectCode("CAPTURE_SOURCE_FIELD_MISSING")
  case EventNestedTooDeep extends DefectCode("EVENT_NESTED_TOO_DEEP")

object DefectCode:
  private[marcel] def fromWire(wire: String): Option[DefectCode] = values.find(_.wire == wire)
