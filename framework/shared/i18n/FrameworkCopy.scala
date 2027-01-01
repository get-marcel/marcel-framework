package marcel.i18n

/** Every user-visible string the FRAMEWORK itself renders — the Tyrian shell, the 404 page, the UI
  * kit's default labels and aria labels, the built-in validation messages, the structural writer
  * and access rejections, the server-side auth failures, and the bundled auth pages' copy.
  *
  * The framework's own copy manifest, built out of the same [[CopyText]] / [[CopyPlural]] model an
  * app uses and closed by the same completeness macro — but a SEPARATE ownership domain. An app's
  * `CopyCatalog.complete[Schema](...)` never lists a framework string, the framework never lists an
  * app's, and the runtime merges the framework catalog first with the app's on top.
  *
  * A definition with `{placeholders}` is a TEMPLATE: the call site passes the dynamic part as an
  * argument (`Message(FrameworkCopy.missingRef, "entity" -> name)`) so the sentence can be
  * reordered by the translation instead of being concatenated in Scala.
  */
object FrameworkCopy:
  val membershipIdentityInvalid = copy(
    "Membership and application identity must reference its User, or an invitation email before registration."
  )
  val membershipIdentityImmutable = copy("An existing User identity cannot be reassigned.")

  val actionRejected = copy("Action rejected.")
  val queryRejected = copy("Query rejected.")
  val fileUploadFailed = copy("The file could not be stored. Try again in a moment.")
  val fileUploadConflict = copy(
    "The data changed while the file was being stored. Try again."
  )
  val updateThrew = copy(
    "Something went wrong — the error was reported. Reload if the app misbehaves."
  )
  val commandWaitingConnection = copy(
    "Waiting for a connection to verify this action. Keep this form open."
  )
  val commandVerifying = copy("Verifying whether this action was saved. Keep this form open.")
  val commandRetryOriginal = copy(
    "This action is still unconfirmed. Submit again to safely retry the original action."
  )
  val commandRetrying = copy("Retrying the original action. Wait for it to finish.")
  val commandOutcomeUnknown = copy(
    "The server did not confirm this action. Check the latest data before trying again."
  )
  val commandNotSavedWhileUpdating = copy(
    "The app is being updated and this action was not saved. Try again."
  )
  val commandResultUnreadable = copy(
    "The server replied, but the action result could not be read. Check the latest data before trying again."
  )
  val actionRetryOriginal = copy(
    "This action is still unconfirmed. Choose it again to retry, or choose another action to continue."
  )
  val queryTransportFailed = copy("The query failed — try again in a moment.")
  val queryResultUnreadable = copy("Could not read the query result: {reason}")
  val lostServerUpdate = copy("Lost a server update — refresh the page if anything looks stale.")
  val pageReadUnavailable = copy("Part of this page could not be loaded.")
  val internalNavigationError = copy("Internal navigation error — see console.")
  val connecting = copy("Connecting...")
  val offline = copy(
    "You're offline — live updates are paused and changes won't be saved until you reconnect."
  )
  val serverUnavailable = copy(
    "The server isn't responding — changes won't be saved until it's back. Retrying…"
  )
  val connectionLost = copy("Connection lost.")
  val connectionRestored = copy("Connection restored.")
  val crashTitle = copy("Something went wrong rendering this page")
  val crashBody = copy("The error was reported automatically. Reload the page to continue.")
  val httpStatus = copy("HTTP {status}")

  val nothingLivesAt = copy("Nothing lives at {path}")
  val backToHome = copy("Back to home")

  val noResults = copy("No results.")
  val selectAllRows = copy("Select all rows")
  val selectRow = copy("Select row")
  val selectPlaceholder = copy("Select...")
  val currentOptionUnavailable = copy("Current option unavailable")
  val searchPlaceholder = copy("Search...")
  val loading = copy("Loading")
  val dismiss = copy("Dismiss")
  val pagination = copy("pagination")
  val goToPreviousPage = copy("Go to previous page")
  val previous = copy("Previous")
  val goToNextPage = copy("Go to next page")
  val next = copy("Next")
  val morePages = copy("More pages")
  val breadcrumb = copy("breadcrumb")
  val more = copy("More")
  val previousSlide = copy("Previous slide")
  val nextSlide = copy("Next slide")
  val goToSlide = copy("Go to slide {n}")
  val previousMonth = copy("Previous month")
  val nextMonth = copy("Next month")
  val toggleSidebar = copy("Toggle Sidebar")
  val commandPaletteSearch = copy("Command palette search")
  val commandPalettePlaceholder = copy("Type a command or search...")
  val pickADate = copy("Pick a date")
  val barChart = copy("Bar chart")
  val lineChart = copy("Line chart")

  val mustBeNonEmpty = copy("Must not be empty")
  val minLength = copy("Must have at least {min} characters")
  val maxLength = copy("Must have at most {max} characters")
  val lengthOutOfRange = copy("Must have between {min} and {max} characters")
  val mustBePositive = copy("Must be greater than zero")
  val mustBeNonNegative = copy("Must be zero or more")
  val mustBeBetween = copy("Must be between {min} and {max}")
  val mustBeWholeNumber = copy("Must be a whole number")
  val invalidEmail = copy("Enter a valid email address")
  val invalidUrl = copy("Enter a valid URL")
  val invalidSlug = copy("Use only lowercase letters, numbers and hyphens")
  val invalidPhone = copy("Enter a valid phone number")
  val invalidHexColor = copy("Choose a valid color")
  val colorEmpty = copy("No color selected")
  val colorUnrecognized = copy("Unrecognized color: {value}")
  val colorChoose = copy("Choose color")
  val colorChange = copy("Change color")
  val colorClear = copy("Remove color")
  val colorChooseConfirm = copy("Choose and confirm the color")
  val colorCustom = copy("Custom color")
  val colorConfirm = copy("Use this color")
  val colorCancel = copy("Cancel color selection")
  val colorBlack = copy("Black")
  val colorBlue = copy("Blue")
  val colorGreen = copy("Green")
  val colorOrange = copy("Orange")
  val invalidDate = copy("Enter a valid date")
  val dateBeforeMinimum = copy("Enter a date on or after {min}")
  val dateAfterMaximum = copy("Enter a date on or before {max}")
  val invalidMonth = copy("Enter a valid month")
  val invalidWeek = copy("Enter a valid week")
  val monthBeforeMinimum = copy("Enter a month on or after {min}")
  val monthAfterMaximum = copy("Enter a month on or before {max}")
  val invalidTime = copy("Enter a valid time")
  val timeBeforeMinimum = copy("Enter a time at or after {min}")
  val timeAfterMaximum = copy("Enter a time at or before {max}")
  val timeOutsideOvernightRange = copy("Enter a time from {min} through {max}")
  val timeStepMismatch = copy("Use increments of {step} seconds from {base}")
  val invalidDateTime = copy("Enter a valid date and time")
  val invalidInterval = copy("Enter a valid start and end")
  val intervalEndNotAfterStart = copy("The end must be after the start")
  val timeOfDayIntervalEmpty = copy("The end time must differ from the start time")
  val dateIntervalLastBeforeFirst = copy("The last day must be on or after the first day")
  val monthIntervalLastBeforeFirst = copy("The last month must be on or after the first month")
  val intervalStart = copy("Start", context = "interval endpoint")
  val intervalEnd = copy("End", context = "interval endpoint")
  val intervalEndsNextDay = copy("Ends the next day")
  val invalidNumber = copy("Enter a valid number")
  val invalidSliderValue = copy("Choose a value on the slider scale")
  val invalidMoney = copy("Enter an amount in the format {example}")
  val moneyPrecision = copy("Use at most two decimal places")
  val moneyOutOfRange = copy("This amount is too large")
  val invalidDuration = copy("Enter a duration such as {example}")
  val durationOutOfRange = copy("This duration is too long")
  val fileClear = copy("Clear selected file")
  val fileReading = copy("Wait for the selected file to finish reading.")
  val fileUnreadable = copy("The selected file could not be read. Select it again.")
  val fileSingleRequired = copy("Select one file.")
  val requiredFieldMissing = copy("This field is required")
  val unknownField = copy("Unknown field")
  val typeMismatch = copy("Invalid value")
  val invalidFormat = copy("Enter a value in the requested format")
  val invalidEnumValue = copy("Choose one of the available options")
  val invalidForm = copy("The form has errors")

  val editConflictCurrentValue = copy("Current value: {value}")
  val editConflictEmptied = copy("This field was emptied while you were editing.")
  val editConflictChanged = copy("This value changed while you were editing.")
  val booleanYes = copy("Yes")
  val booleanNo = copy("No")
  val weekOfYear = copy("Week {week}, {year}")
  val offlineActionNotSent = copy(
    "This action wasn't sent because the app was offline. Try again when you have a connection."
  )
  val serverUnavailableActionNotSent = copy(
    "The server isn't responding — this action wasn't sent. Try again in a moment."
  )
  val commandHttpError = copy("The action could not be completed.")
  val pageOutdated = copy("This page was updated. Reload to continue.")
  val saveFailed = copy("This could not be saved. Try again later.")

  val effectLifecycleInvalid = copy("Effect {ref} cannot change state: {reason}")
  val jobLifecycleInvalid = copy("Job {ref} cannot change state: {reason}")
  val effectReconciliationExplanationEmpty = copy(
    "Reconciling an effect requires an explanation from the operator"
  )
  val effectNotNeedsManualReconciliation = copy(
    "Effect {ref} is {state}; it can only be reconciled from NeedsManualReconciliation"
  )
  val unknownEntityName = copy("Unknown entity {entity}")
  val missingRef = copy("{entity} {ref} does not exist")
  val refAlreadyExists = copy("{entity} {ref} already exists")
  val captureSourceMissing = copy("The selected record no longer exists.")
  val referencedEntityPending = copy("This record is still being saved. Try again in a moment.")
  val invalidSyncRequest = copy(
    "The app sent a request the server could not read. Reload the page."
  )
  val webhookBodyNotJson = copy("The webhook body is not JSON: {problem}")
  val unknownFieldIn = copy("Unknown field {field} in {entity}")
  val requiredFieldMissingIn = copy("Required field {field} is missing in {entity}")
  // Renders TypeMismatch messages already in event logs; never remove.
  val fieldMustBeOfType = copy("{field} must be {expected}")
  val fieldMustBeText = copy("{field} must be a string")
  val fieldMustBeNumber = copy("{field} must be a number")
  val fieldMustBeTrueOrFalse = copy("{field} must be true or false")
  val fieldMustBeCalendarDate = copy("{field} must be a calendar-valid YYYY-MM-DD date")
  val fieldMustBeEpochMillis = copy("{field} must be an instant in epoch milliseconds")
  val fieldEpochMillisLooksLikeSeconds = copy(
    "{field} must be in epoch milliseconds, but {value} decodes to the early 1970s — " +
      "it looks like epoch seconds (multiply by 1000?)"
  )
  val fieldEpochMillisOutOfRange = copy(
    "{field} must be in epoch milliseconds between 1900-01-01 and 2200-01-01, got {value}"
  )
  val fieldMustBeCents = copy("{field} must be a whole number of cents")
  val fieldMustBeMilliseconds = copy("{field} must be a whole number of milliseconds")
  val fieldMustBeStoredFileKey = copy("{field} must be the key of a stored file")
  val fieldCentsOutOfRange = copy(
    "{field} must be in cents between -1e15 and 1e15, got {value} — unit corruption?"
  )
  val fieldMustBeOneOf = copy("{field} must be one of {allowed}")
  val refTargetNotFound = copy("{field} points at a {entity} that does not exist")
  val emptyScopeMutation = copy("The scope grant or revoke for {user} carries no scopes")
  val unknownScope = copy("Scope {scope} is not declared in the app's scope registry")
  val systemEntityNotWritable = copy(
    "{entity} is a system entity and cannot be written from a command handler"
  )
  val frameworkIdMismatch = copy(
    "Field {field} carries id {payloadId} but the event targets {entity} {ref}"
  )
  val illegalTransition = copy("{entity}.{field}: '{from}' to '{to}' is not a declared transition")
  val terminalStateFrozen = copy(
    "This {entity} is in the final state '{state}' and cannot be changed"
  )
  val invalidInitialState = copy("{entity}.{field} must start at '{expected}', but is '{got}'")
  val deleteForbiddenInState = copy("A {entity} in state '{state}' cannot be deleted")
  val invalidTransitionLabel = copy(
    "{entity}: the transition label '{label}' was rejected — {reason}"
  )
  val missingWorkflowStateValue = copy("{entity}.{field} has no current value")
  val immutableRecordUpdated = copy(
    "{entity} is an immutable record; create a correction, a reversal, or a superseding record"
  )
  val lifecycleTermsUpdated = copy(
    "{entity} is a lifecycle record; only its lifecycle field may change (attempted: {fields})"
  )
  val lifecycleRecordMissingWorkflow = copy(
    "{entity} is a lifecycle record but has no compiled workflow"
  )
  val durableRecordDeleted = copy(
    "{entity} is a durable record; cancel, void, reverse, or supersede it instead"
  )
  val capturedFieldMismatch = copy(
    "{entity}.{field} must equal the captured {sourceEntity}.{sourceField}"
  )
  val transitionFactCardinality = copy(
    "The '{transition}' transition of {entity} requires exactly one {factEntity}; found {found}"
  )
  val transitionFactNotImmutable = copy(
    "{entity} is used as a transition fact and must be an immutable record"
  )
  val transitionFactEdgeMismatch = copy(
    "{entity}.{field} does not match the transition's {side} state"
  )
  val ownerFieldImmutable = copy("{entity}.{field} is the owner field and cannot be rewritten")
  val invalidJobAttempt = copy("Job {job} cannot start a new attempt: {reason}")
  val invalidJobLeaseRenewal = copy("Job {job} cannot renew its attempt lease: {reason}")
  val invalidJobOutcome = copy("Job {job} cannot accept this outcome: {reason}")

  val forbidden = copy("You do not have permission to do this.")
  val notOwner = copy("You do not own this resource.")
  val invalidToken = copy("Invalid or missing token.")
  val requiresLogin = copy("You need to sign in to do this.")
  val notAssigned = copy("Only the user assigned to this {entity} may change it.")
  val notEntityOwner = copy("Only the owner of this {entity} may change it.")
  val writeForbidden = copy("{entity} rows are only written by framework paths.")
  val writeRuleRowUndecodable = copy(
    "The write rule for {entity} could not be evaluated: the row does not decode."
  )
  val scopesRuleRowUndecodable = copy(
    "The scopes-grant rule could not be evaluated: the user row does not decode."
  )
  val writeRuleMissing = copy("No write rule is declared for {entity}.")
  val scopesWriteForbidden = copy("Granting or revoking scopes requires a declared rule.")
  val scopesWriteFromCommandOnly = copy(
    "Scopes can only be granted from a gated command or a migration."
  )
  val scopesWriteBoundedAsync = copy(
    "Bounded async system authority cannot grant or revoke user scopes."
  )
  val asyncActorDeleted = copy("The async principal {actor} no longer exists.")
  val asyncActorInactive = copy("The async principal {actor} is inactive.")
  val asyncActorNotAdmitted =
    copy("The async principal {actor} is not an active member.")
  val asyncWriteScopeDenied = copy("System async authority does not permit writes to {entity}.")
  val scopeGrantEmpty = copy("No scopes were given to grant or revoke.")

  /** The same refusal covers grants AND revokes — the budget governs both — so the wording is
    * "change", not "hand out".
    */
  val scopeBudgetExceeded = copy("This command may not change these scopes: {scopes}")

  val fieldAlreadyTaken = copy("{field} is already taken")
  val keyAlreadyTaken = copy("({fields}) is already taken")

  /** One sentence per bound direction. The bound word is part of the template rather than an
    * argument spliced into it: "at most" is the framework's own English, so a catalog that
    * translates the sentence must get to translate that word with it.
    */
  val invariantAtMostExceeded = copy("{entity}: at most {limit} per {group} (found {measured})")
  val invariantAtLeastNotMet = copy("{entity}: at least {limit} per {group} (found {measured})")
  val invariantAtMostExceededPerValueGroup =
    copy("{entity}: at most {limit} per group (found {measured})")
  val invariantAtLeastNotMetPerValueGroup =
    copy("{entity}: at least {limit} per group (found {measured})")

  // Renders Arg.Translated("group") in event logs; never remove.
  val defaultGroupLabel = copy("group")

  val invariantOverlappingRanges = copy("{entity}: overlapping ranges")
  val invariantSameParentMismatch =
    copy("{entity}: referenced {parent} belongs to a different parent")
  val invariantThrew = copy("An invariant check failed to run.")
  val writeConstraintThrew = copy("A write constraint failed to run.")

  /** Count-dependent, so it is a [[Message.plural]] rather than a template with a `{count}`: "1
    * project still reference it" is not a sentence. The `one` form is the catalog key ([[all]]
    * lists it), and `{n}` is the count the plural renderer injects.
    */
  val refsExist = plural(
    one = "Cannot delete {entity} {ref}: {n} {referrer} still references it through {field}",
    other = "Cannot delete {entity} {ref}: {n} {referrer} still reference it through {field}"
  )

  val transitionForbidden = copy("You are not allowed to {transition} this {entity}.")
  val entityNotFound = copy("{entity} not found")
  val transitionIllegalFromState = copy(
    "Cannot {transition} a {entity} in state '{state}' (it must be one of {allowed})"
  )
  val workflowStateMissing = copy("{entity} has no current workflow state")

  val serverError = copy("Something went wrong on the server.")
  val tooManyAttempts = copy("Too many attempts — wait a moment and try again.")

  val ownerAlreadyExists = copy(
    "The owner already exists — this app's first admin has already been set up."
  )
  val firstAdminAlreadyExists = copy(
    "The first admin already exists; bootstrap only works on an empty user table."
  )
  val accountDisabled = copy(
    "That email belongs to a disabled account — reactivate it or claim a different email."
  )
  val accountOwnershipUnproven = copy(
    "That email already has a password account in this app, and nothing proves who created it. Use a different email."
  )
  val accountExists = copy(
    "An account with this email already exists; sign in and link the provider from your account."
  )
  val registrationClosed = copy("Public registration is closed.")
  val cannotInvitePeople = copy("You can't invite people to this app.")
  val cannotDecideRequests = copy("You can't decide access requests in this app.")
  val cannotManagePeople = copy("You can't manage people in this app.")
  val cannotViewPeople = copy("You can't see the people in this app.")
  val personOutsideAuthority = copy("You can't manage someone with these roles: {roles}.")
  val rolesOutsideAuthority = copy("You can't assign these roles: {roles}.")
  val personAlreadyActive = copy("This person already has access. Change their roles instead.")
  val personAlreadyInvited = copy(
    "This person already has an invitation. Resend it instead."
  )
  val personAwaitingApproval = copy(
    "This person is waiting for approval. Approve or decline their request instead."
  )
  val personRemoved = copy("This person was removed. Restore their access instead.")
  val personDeclined = copy("This person's last request was declined.")
  val personBlocked = copy("This person is blocked. Unblock them first.")
  val personWithoutAccess = copy("This person has no access to this app.")
  val wouldLeaveNoManager = copy(
    "Someone else must be able to manage people first. Give another person that access."
  )
  val youAlreadyHaveAccess = copy("You already have access to this app.")
  val yourRequestIsWaiting = copy("Your request is waiting for approval.")
  val youAreInvited = copy("You were invited. Use the link in your invitation email.")
  val accessNotAvailable = copy("This app is not open to you.")
  val entryClosed = copy("This app only admits invited people.")
  val invitationLinkInvalid = copy("This invitation link is not valid. Ask for a new invitation.")
  val invitationLinkReplaced = copy(
    "This invitation link was replaced by a newer one. Use the latest email."
  )
  val invitationLinkExpired = copy(
    "This invitation link has expired. Ask for a new invitation."
  )
  val invitationLimitReached = copy(
    "Too many invitation emails went to this person or this app recently. Try again later."
  )
  val invitationsUnavailable = copy("Invitations are not available for this app right now.")
  val passwordTooShort = copy("Password must be at least {min} characters")
  val newPasswordTooShort = copy("The new password must be at least {min} characters")
  val firstAdminNeedsPassword = copy(
    "No social login method is enabled — the first admin needs a password."
  )

  val loginMethodsLoadFailed = copy(
    "Could not load sign-in options. Check your connection and try again."
  )
  val tryAgain = copy("Try again")
  val signInToContinue = copy("Sign in to continue")
  val signIn = copy("Sign in")
  val emailLabel = copy("Email")
  val passwordLabel = copy("Password")
  val createAccount = copy("Create account")
  val atLeastEightCharacters = copy("At least 8 characters.")
  val noAccountYet = copy("No account?")
  val createOne = copy("Create one")
  val alreadyHaveAnAccount = copy("Already have an account?")
  val registrationClosedPage = copy(
    "Public registration is disabled for this app. Ask an admin for an account."
  )
  val signingYouIn = copy("Signing you in…")
  val backToSignIn = copy("Back to sign in")
  val or = copy("or")
  val continueWithGoogle = copy("Continue with Google")
  val continueWithGitHub = copy("Continue with GitHub")
  val continueWithProvider = copy("Continue with {provider}")
  val wrongEmailOrPassword = copy("Wrong email or password.")
  val networkError = copy("Network error")
  val registrationDisabled = copy("Public registration is disabled for this app.")
  val emailAlreadyRegistered = copy("That email is already registered.")
  val passwordAtLeastEight = copy("Password must be at least 8 characters.")
  val signInFailed = copy("Sign-in failed")
  val missingSignInToken = copy("Missing sign-in token.")
  val signInNotStartedHere = copy(
    "Sign-in not started in this browser. Start again from the login page."
  )

  val resetYourPassword = copy("Reset your password")
  val forgotPassword = copy("Forgot password?")
  val forgotPasswordIntro = copy(
    "Enter your email and we will send you a link to choose a new password."
  )
  val sendResetLink = copy("Send reset link")
  val resetLinkSent = copy(
    "If this email has an account, we sent a link to choose a new password. " +
      "Check your spam folder too."
  )
  val chooseNewPassword = copy("Choose a new password")
  val newPasswordLabel = copy("New password")
  val confirmNewPasswordLabel = copy("Confirm new password")
  val saveNewPassword = copy("Save new password")
  val passwordsDoNotMatch = copy("The passwords do not match.")
  val resetLinkInvalid = copy("This link is not valid. Ask for a new one.")
  val resetLinkExpired = copy("This link has expired. Ask for a new one.")
  val resetLinkUsed = copy("This link was already used. Ask for a new one.")
  val sendNewLink = copy("Send a new link")
  val passwordResetNotAvailable = copy("Password reset is not available for this app.")
  val passwordResetEmailIntro = copy(
    "We received a request to choose a new password for your account."
  )
  val invitationEmailSubject = copy("You have been invited")
  val invitationEmailIntro = copy("You have been invited to join this app.")
  val acceptInvitation = copy("Accept the invitation")
  val accessWaitingTitle = copy("Waiting for approval")
  val accessWaitingBody = copy("Someone has to approve your request. This page updates by itself.")
  val accessDeclinedTitle = copy("Request declined")
  val accessDeclinedBody = copy("Your request to join this app was declined.")
  val accessNoneTitle = copy("No access")
  val accessNoneBody = copy("You do not have access to this app. Ask the people who run it.")
  val accessInvitedTitle = copy("You have an invitation")
  val accessInvitedBody = copy("Open the link in your invitation email to join.")
  val accessRequestBody = copy("You are signed in, but you do not have access to this app yet.")
  val requestAccess = copy("Request access")
  val requestAccessAgain = copy("Request access again")
  val signOut = copy("Sign out")
  val invitationPageIntro = copy("Choose a password to finish joining this app.")
  val setPasswordAndJoin = copy("Set password and join")
  val invitationAccepted = copy("Invitation accepted. Sign in to continue.")
  val peopleTitle = copy("People")
  val peopleBackToApp = copy("Back to the app")
  val peopleInviteTitle = copy("Invite someone")
  val peopleRolesLabel = copy("Roles")
  val peopleSendInvitation = copy("Send invitation")
  val peopleInvitationSent = copy("Invitation sent.")
  val peopleNobodyYet = copy("Nobody is here yet.")
  val peopleStandingActive = copy("Active")
  val peopleStandingInvited = copy("Invited")
  val peopleStandingRemoved = copy("Removed")
  val peopleStandingDeclined = copy("Declined")
  val peopleStandingBlocked = copy("Blocked")
  val peopleDeliveryPending = copy("Sending the invitation email")
  val peopleDeliveryDelivered = copy("Invitation email sent")
  val peopleDeliveryFailed = copy("The invitation email could not be sent")
  val peopleActionResend = copy("Send again")
  val peopleActionApprove = copy("Approve")
  val peopleActionDecline = copy("Decline")
  val peopleActionBlock = copy("Block")
  val peopleActionUnblock = copy("Unblock")
  val peopleActionChangeRoles = copy("Change roles")
  val peopleActionRemove = copy("Remove")
  val peopleActionRestore = copy("Restore")
  val peopleSave = copy("Save")
  val peopleCancel = copy("Cancel")
  val peopleNoRoles = copy("No roles")
  val peopleRestoreTitle = copy("Restore access")
  val peopleRestoreBody = copy("They will get these roles back. Check them before you confirm.")
  val peopleRestoreBodyNoRoles = copy(
    "They will get access back with no roles. You can give roles afterwards."
  )
  val peopleInvalidInput = copy("Check what you typed and try again.")
  val peopleRestoreConfirm = copy("Restore with these roles")
  val peopleRemoveTitle = copy("Remove this person?")
  val peopleRemoveBody = copy("They lose access right away. You can restore them later.")
  val peopleHistoryTitle = copy("History")
  val peopleHistoryApproved = copy("Approved")
  val peopleHistoryUnblocked = copy("Unblocked")
  val peopleDecidedBy = copy("by {person}")
  val peopleDecidedByModeChange = copy("when the way people join changed")
  val peopleRolesOutsideAuthority = copy("You can't give these roles.")
  val peopleTargetOutsideAuthority = copy("You can't manage this person.")
  val invitationEmailExpiry = copy(
    "This link is valid for {days} days. If you did not expect it, ignore this email."
  )
  val passwordResetEmailExpiry = copy(
    "This link works once and is valid for {hours} h. If you did not ask for it, ignore this email."
  )

  /** The framework's manifest, closed the same way an app's is. It is a SEPARATE ownership domain:
    * an app never lists a framework string, and the framework never lists an app's. Runtime loading
    * merges the framework catalog first and the app's over it.
    */
  val definitions = CopyCatalog.completeFramework(
    membershipIdentityInvalid,
    membershipIdentityImmutable,
    actionRejected,
    queryRejected,
    fileUploadFailed,
    fileUploadConflict,
    updateThrew,
    commandWaitingConnection,
    commandVerifying,
    commandRetryOriginal,
    commandRetrying,
    commandOutcomeUnknown,
    commandNotSavedWhileUpdating,
    commandResultUnreadable,
    actionRetryOriginal,
    queryTransportFailed,
    queryResultUnreadable,
    lostServerUpdate,
    pageReadUnavailable,
    internalNavigationError,
    connecting,
    offline,
    serverUnavailable,
    connectionLost,
    connectionRestored,
    crashTitle,
    crashBody,
    httpStatus,
    nothingLivesAt,
    backToHome,
    noResults,
    selectAllRows,
    selectRow,
    selectPlaceholder,
    currentOptionUnavailable,
    searchPlaceholder,
    loading,
    dismiss,
    pagination,
    goToPreviousPage,
    previous,
    goToNextPage,
    next,
    morePages,
    breadcrumb,
    more,
    previousSlide,
    nextSlide,
    goToSlide,
    previousMonth,
    nextMonth,
    toggleSidebar,
    commandPaletteSearch,
    commandPalettePlaceholder,
    pickADate,
    barChart,
    lineChart,
    mustBeNonEmpty,
    minLength,
    maxLength,
    lengthOutOfRange,
    mustBePositive,
    mustBeNonNegative,
    mustBeBetween,
    mustBeWholeNumber,
    invalidEmail,
    invalidUrl,
    invalidSlug,
    invalidPhone,
    invalidHexColor,
    colorEmpty,
    colorUnrecognized,
    colorChoose,
    colorChange,
    colorClear,
    colorChooseConfirm,
    colorCustom,
    colorConfirm,
    colorCancel,
    colorBlack,
    colorBlue,
    colorGreen,
    colorOrange,
    invalidDate,
    dateBeforeMinimum,
    dateAfterMaximum,
    invalidMonth,
    invalidWeek,
    monthBeforeMinimum,
    monthAfterMaximum,
    invalidTime,
    timeBeforeMinimum,
    timeAfterMaximum,
    timeOutsideOvernightRange,
    timeStepMismatch,
    invalidDateTime,
    invalidInterval,
    intervalEndNotAfterStart,
    timeOfDayIntervalEmpty,
    dateIntervalLastBeforeFirst,
    monthIntervalLastBeforeFirst,
    intervalStart,
    intervalEnd,
    intervalEndsNextDay,
    invalidNumber,
    invalidSliderValue,
    invalidMoney,
    moneyPrecision,
    moneyOutOfRange,
    invalidDuration,
    durationOutOfRange,
    fileClear,
    fileReading,
    fileUnreadable,
    fileSingleRequired,
    requiredFieldMissing,
    unknownField,
    typeMismatch,
    invalidFormat,
    invalidEnumValue,
    invalidForm,
    editConflictCurrentValue,
    editConflictEmptied,
    editConflictChanged,
    booleanYes,
    booleanNo,
    weekOfYear,
    offlineActionNotSent,
    serverUnavailableActionNotSent,
    commandHttpError,
    pageOutdated,
    saveFailed,
    effectLifecycleInvalid,
    jobLifecycleInvalid,
    effectReconciliationExplanationEmpty,
    effectNotNeedsManualReconciliation,
    unknownEntityName,
    missingRef,
    refAlreadyExists,
    captureSourceMissing,
    referencedEntityPending,
    invalidSyncRequest,
    webhookBodyNotJson,
    unknownFieldIn,
    requiredFieldMissingIn,
    fieldMustBeOfType,
    fieldMustBeText,
    fieldMustBeNumber,
    fieldMustBeTrueOrFalse,
    fieldMustBeCalendarDate,
    fieldMustBeEpochMillis,
    fieldEpochMillisLooksLikeSeconds,
    fieldEpochMillisOutOfRange,
    fieldMustBeCents,
    fieldMustBeMilliseconds,
    fieldMustBeStoredFileKey,
    fieldCentsOutOfRange,
    fieldMustBeOneOf,
    refTargetNotFound,
    emptyScopeMutation,
    unknownScope,
    systemEntityNotWritable,
    frameworkIdMismatch,
    illegalTransition,
    terminalStateFrozen,
    invalidInitialState,
    deleteForbiddenInState,
    invalidTransitionLabel,
    missingWorkflowStateValue,
    immutableRecordUpdated,
    lifecycleTermsUpdated,
    lifecycleRecordMissingWorkflow,
    durableRecordDeleted,
    capturedFieldMismatch,
    transitionFactCardinality,
    transitionFactNotImmutable,
    transitionFactEdgeMismatch,
    ownerFieldImmutable,
    invalidJobAttempt,
    invalidJobLeaseRenewal,
    invalidJobOutcome,
    forbidden,
    notOwner,
    invalidToken,
    requiresLogin,
    notAssigned,
    notEntityOwner,
    writeForbidden,
    writeRuleRowUndecodable,
    scopesRuleRowUndecodable,
    writeRuleMissing,
    scopesWriteForbidden,
    scopesWriteFromCommandOnly,
    scopesWriteBoundedAsync,
    asyncActorDeleted,
    asyncActorInactive,
    asyncActorNotAdmitted,
    asyncWriteScopeDenied,
    scopeGrantEmpty,
    scopeBudgetExceeded,
    fieldAlreadyTaken,
    keyAlreadyTaken,
    invariantAtMostExceeded,
    invariantAtLeastNotMet,
    invariantAtMostExceededPerValueGroup,
    invariantAtLeastNotMetPerValueGroup,
    defaultGroupLabel,
    invariantOverlappingRanges,
    invariantSameParentMismatch,
    invariantThrew,
    writeConstraintThrew,
    refsExist,
    transitionForbidden,
    entityNotFound,
    transitionIllegalFromState,
    workflowStateMissing,
    serverError,
    tooManyAttempts,
    ownerAlreadyExists,
    firstAdminAlreadyExists,
    accountDisabled,
    accountOwnershipUnproven,
    accountExists,
    registrationClosed,
    cannotInvitePeople,
    cannotDecideRequests,
    cannotManagePeople,
    cannotViewPeople,
    personOutsideAuthority,
    rolesOutsideAuthority,
    personAlreadyActive,
    personAlreadyInvited,
    personAwaitingApproval,
    personRemoved,
    personDeclined,
    personBlocked,
    personWithoutAccess,
    wouldLeaveNoManager,
    youAlreadyHaveAccess,
    yourRequestIsWaiting,
    youAreInvited,
    accessNotAvailable,
    entryClosed,
    invitationLinkInvalid,
    invitationLinkReplaced,
    invitationLinkExpired,
    invitationLimitReached,
    invitationsUnavailable,
    passwordTooShort,
    newPasswordTooShort,
    firstAdminNeedsPassword,
    loginMethodsLoadFailed,
    tryAgain,
    signInToContinue,
    signIn,
    emailLabel,
    passwordLabel,
    createAccount,
    atLeastEightCharacters,
    noAccountYet,
    createOne,
    alreadyHaveAnAccount,
    registrationClosedPage,
    signingYouIn,
    backToSignIn,
    or,
    continueWithGoogle,
    continueWithGitHub,
    continueWithProvider,
    wrongEmailOrPassword,
    networkError,
    registrationDisabled,
    emailAlreadyRegistered,
    passwordAtLeastEight,
    signInFailed,
    missingSignInToken,
    signInNotStartedHere,
    resetYourPassword,
    forgotPassword,
    forgotPasswordIntro,
    sendResetLink,
    resetLinkSent,
    chooseNewPassword,
    newPasswordLabel,
    confirmNewPasswordLabel,
    saveNewPassword,
    passwordsDoNotMatch,
    resetLinkInvalid,
    resetLinkExpired,
    resetLinkUsed,
    sendNewLink,
    passwordResetNotAvailable,
    peopleTitle,
    peopleBackToApp,
    peopleInviteTitle,
    peopleRolesLabel,
    peopleSendInvitation,
    peopleInvitationSent,
    peopleNobodyYet,
    peopleStandingActive,
    peopleStandingInvited,
    peopleStandingRemoved,
    peopleStandingDeclined,
    peopleStandingBlocked,
    peopleDeliveryPending,
    peopleDeliveryDelivered,
    peopleDeliveryFailed,
    peopleActionResend,
    peopleActionApprove,
    peopleActionDecline,
    peopleActionBlock,
    peopleActionUnblock,
    peopleActionChangeRoles,
    peopleActionRemove,
    peopleActionRestore,
    peopleSave,
    peopleCancel,
    peopleNoRoles,
    peopleRestoreTitle,
    peopleRestoreBody,
    peopleRestoreBodyNoRoles,
    peopleInvalidInput,
    peopleRestoreConfirm,
    peopleRemoveTitle,
    peopleRemoveBody,
    peopleHistoryTitle,
    peopleHistoryApproved,
    peopleHistoryUnblocked,
    peopleDecidedBy,
    peopleDecidedByModeChange,
    peopleRolesOutsideAuthority,
    peopleTargetOutsideAuthority,
    passwordResetEmailIntro,
    passwordResetEmailExpiry,
    invitationEmailSubject,
    invitationEmailIntro,
    acceptInvitation,
    accessWaitingTitle,
    accessWaitingBody,
    accessDeclinedTitle,
    accessDeclinedBody,
    accessNoneTitle,
    accessNoneBody,
    accessInvitedTitle,
    accessInvitedBody,
    accessRequestBody,
    requestAccess,
    requestAccessAgain,
    signOut,
    invitationPageIntro,
    setPasswordAndJoin,
    invitationAccepted,
    invitationEmailExpiry
  )
