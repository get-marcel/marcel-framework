package marcel.core

/** `inline` so `marcel app describe` reads each code off its literal type. */
object FrameworkErrors:

  inline val Forbidden = "FORBIDDEN"
  inline val RequiresLogin = "REQUIRES_LOGIN"
  inline val NotOwner = "NOT_OWNER"
  inline val NotFound = "NOT_FOUND"
  inline val WriteForbidden = "WRITE_FORBIDDEN"
  inline val ScopesWriteForbidden = "SCOPES_WRITE_FORBIDDEN"
  inline val ScopeGrantEmpty = "SCOPE_GRANT_EMPTY"
  inline val ScopeBudgetExceeded = "SCOPE_BUDGET_EXCEEDED"
  inline val AlreadyBootstrapped = "ALREADY_BOOTSTRAPPED"
  inline val UserDisabled = "USER_DISABLED"

  inline val InvariantViolation = "INVARIANT_VIOLATION"
  inline val InvariantThrew = "INVARIANT_THREW"
  inline val WriteConstraintThrew = "WRITE_CONSTRAINT_THREW"
  inline val RefsExist = "REFS_EXIST"
  inline val UniquenessViolation = "UNIQUENESS_VIOLATION"

  inline val InvalidArgs = "INVALID_ARGS"
  inline val OutdatedPage = "OUTDATED_PAGE"
  inline val EditConflict = "EDIT_CONFLICT"
  inline val Rejected = "REJECTED"
  inline val Unknown = "UNKNOWN"
  inline val Offline = "OFFLINE"
  inline val ServerUnavailable = "SERVER_UNAVAILABLE"
  inline val ReferencedEntityPending = "REFERENCED_ENTITY_PENDING"
  inline val MissingSecret = "MISSING_SECRET"
  inline val HandlerThrew = "HANDLER_THREW"
  inline val FileUploadFailed = "FILE_UPLOAD_FAILED"
  inline val FileUploadConflict = "FILE_UPLOAD_CONFLICT"
  inline val FileUploadNotPerformed = "FILE_UPLOAD_NOT_PERFORMED"
  inline val FileStorageMissing = "FILE_STORAGE_MISSING"
  inline val QueryThrew = "QUERY_THREW"
  inline val InternalError = "INTERNAL_ERROR"
  inline val InternalEventDraft = "INTERNAL_EVENT_DRAFT"
  inline val ClientReqIdConflict = "CLIENT_REQ_ID_CONFLICT"
  inline val InvalidSyncRequest = "INVALID_SYNC_REQUEST"
  inline val CaptureSourceMissing = "CAPTURE_SOURCE_MISSING"
  inline val UnknownCommand = "UNKNOWN_COMMAND"
  inline val UnknownQuery = "UNKNOWN_QUERY"
  inline val InvalidUrl = "INVALID_URL"
  inline val CommandHttpError = "COMMAND_HTTP_ERROR"
  inline val BadQueryResponse = "BAD_QUERY_RESPONSE"
  inline val TransformFieldDecodeFailed = "TRANSFORM_FIELD_DECODE_FAILED"
  inline val RenameFieldCollision = "RENAME_FIELD_COLLISION"

  inline val InvalidEffectLifecycle = "INVALID_EFFECT_LIFECYCLE"
  inline val InvalidJobLifecycle = "INVALID_JOB_LIFECYCLE"
  inline val EmptyEffectReconciliationExplanation = "EMPTY_EFFECT_RECONCILIATION_EXPLANATION"
  inline val EffectNotNeedsManualReconciliation = "EFFECT_NOT_NEEDS_MANUAL_RECONCILIATION"
  inline val UnknownEntity = "UNKNOWN_ENTITY"
  inline val MissingRef = "MISSING_REF"
  inline val RefAlreadyExists = "REF_ALREADY_EXISTS"
  inline val UnknownField = "UNKNOWN_FIELD"
  inline val RequiredFieldMissing = "REQUIRED_FIELD_MISSING"
  inline val TypeMismatch = "TYPE_MISMATCH"
  inline val InvalidEnumValue = "INVALID_ENUM_VALUE"
  inline val RefNotFound = "REF_NOT_FOUND"
  inline val EmptyScopeMutation = "EMPTY_SCOPE_MUTATION"
  inline val UnknownScope = "UNKNOWN_SCOPE"
  inline val SystemEntityNotWritable = "SYSTEM_ENTITY_NOT_WRITABLE"
  inline val FrameworkIdMismatch = "FRAMEWORK_ID_MISMATCH"
  inline val IllegalTransition = "ILLEGAL_TRANSITION"
  inline val TerminalState = "TERMINAL_STATE"
  inline val InvalidInitialState = "INVALID_INITIAL_STATE"
  inline val DeleteForbiddenInState = "DELETE_FORBIDDEN_IN_STATE"
  inline val InvalidTransitionLabel = "INVALID_TRANSITION_LABEL"
  inline val WorkflowStateMissing = "WORKFLOW_STATE_MISSING"
  inline val ImmutableRecordUpdated = "IMMUTABLE_RECORD_UPDATED"
  inline val LifecycleTermsUpdated = "LIFECYCLE_TERMS_UPDATED"
  inline val LifecycleRecordMissingWorkflow = "LIFECYCLE_RECORD_MISSING_WORKFLOW"
  inline val DurableRecordDeleteForbidden = "DURABLE_RECORD_DELETE_FORBIDDEN"
  inline val CapturedFieldMismatch = "CAPTURED_FIELD_MISMATCH"
  inline val TransitionFactCardinality = "TRANSITION_FACT_CARDINALITY"
  inline val TransitionFactNotImmutable = "TRANSITION_FACT_NOT_IMMUTABLE"
  inline val TransitionFactEdgeMismatch = "TRANSITION_FACT_EDGE_MISMATCH"
  inline val OwnerFieldImmutable = "OWNER_FIELD_IMMUTABLE"
  inline val InvalidJobAttempt = "INVALID_JOB_ATTEMPT"
  inline val InvalidJobLeaseRenewal = "INVALID_JOB_LEASE_RENEWAL"
  inline val InvalidJobOutcome = "INVALID_JOB_OUTCOME"

  // No rule refused these, or `whenDataChangedSinceSeen` answers them.
  private[marcel] val notRefusedByRule: Set[String] =
    Set(
      EditConflict,
      OutdatedPage,
      Offline,
      ServerUnavailable,
      CommandHttpError,
      InvariantThrew,
      WriteConstraintThrew,
      FileUploadFailed,
      FileUploadConflict,
      ReferencedEntityPending
    )
