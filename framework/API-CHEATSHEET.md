# Framework API cheat-sheet (GENERATED — do not edit by hand)

Public signatures of the Marcel framework API, extracted from `framework/{shared,jvm,js}`
by `framework/scripts/gen-api-cheatsheet.py` into one file per area; each area fits in
one read. Find the area that declares your symbol below and open only that file.
`Declares:` lists type names only; find a method, given or extension (`optimisticHint`,
`where`, `exhaustive`, …) by running `rg <name>` on the `api-cheatsheet/` directory next
to this file.

Each section opens with its source's `package` clause. Listed: public declarations, enum
cases, non-opaque `type` alias right-hand sides, short untyped `val` values, and the
`protected` members a subclass implements or calls; `override` members are omitted. In a
trait or abstract class, a member is abstract unless it ends in ` = …` (an overridable
default), is `final` or `inline`, or is a `given … with` instance. A longer untyped `val`
value also shows as ` = …`. Elided as `(...)`: private constructor parameter lists and
parent-constructor arguments.

Handlers extend the app's skeleton classes in `jvm/Handlers.scala` (package `app`) rather
than the framework handler types; command and query specs use the type aliases in the
app's `shared/Entities.scala`.

## `framework/api-cheatsheet/model.md`
Core model: Event, EntityDef, CommandSpec, Rejection, EventDraft
Sources: `shared/core/types.scala`, `shared/core/Rejection.scala`
Import: `import marcel.core.*`
Declares: EventEnvelope, ScopeGrantProof, EventDraft, Cron, BuiltInJobTypes, Event, OnDeleteRule, NumberKind, FieldDef, FrameworkFieldNames, UniqueKey, EntityDef, EntityInstance, DbRows, RawDb, Entity, Created, Updated, EntityRecord, Commit, MarcelError, WriterError, OperationError, CommandSpec, UnknownCommandError, CommandRejectedError, InvalidUrlError, Rejection

## `framework/api-cheatsheet/ids.md`
Ids, RefTo[E] and StoredFileRef
Sources: `shared/core/ids.scala`, `shared/entity/StoredFileRef.scala`
Import: `import marcel.core.*`, `import marcel.entity.*`
Declares: EntityName, EnumName, Ref, RefTo, TempRef, RefTarget, EventId, TxnId, CausationId, ClientReqId, CommandName, QueryName, Version, StoredFileRef

## `framework/api-cheatsheet/entities.md`
Entity values: Entity.create, row update/delete, per-field patches, ref resolve, entity annotations
Sources: `shared/entity/MarcelEntity.scala`, `shared/entity/entityExt.scala`, `shared/entity/Patch.scala`, `shared/entity/ConflictDecision.scala`, `shared/entity/Conflict.scala`, `shared/entity/refResolve.scala`
Import: `import marcel.entity.*`
Declares: MarcelEntity, MarcelEntityCompanion, uniqueKeys, uniqueKeysNormalized, onDelete, ownedBy, systemEntity, unbounded, ephemeral, PatchShape, PatchSchema, Patch, ConflictDecision, Conflict

## `framework/api-cheatsheet/primitives.md`
Domain primitives: NonEmptyString, MoneyCents, BoundedInt, durations, YearWeek, Email, …
Sources: `shared/values/domainPrimitives.scala`, `shared/values/YearWeek.scala`, `shared/values/Email.scala`
Import: `import marcel.values.*`
Declares: DomainPrimitiveFailure, NonBlankStringConstraint, NonEmptyString, PositiveInt, NonNegativeInt, PositiveLong, NonNegativeLong, MinLengthString, MaxLengthString, LengthString, BoundedInt, UrlString, HexColor, HexColorError, Slug, PhoneNumber, PhoneNumberError, MoneyCents, DurationUnit, NonNegativeDuration, PositiveDuration, YearWeekError, YearWeek, Email

## `framework/api-cheatsheet/validation.md`
Validation: MarcelValidator, ValidationCode and FrameworkErrors
Sources: `shared/forms/validation.scala`, `shared/core/FrameworkErrors.scala`
Import: `import marcel.forms.*`, `import marcel.core.*`
Declares: ValidationCode, FieldConstraint, ValidationError, MarcelValidator, ValidationRule, Validate, MarcelPrimitive, FrameworkErrors

## `framework/api-cheatsheet/intervals.md`
Intervals: DateTimeInterval, DateInterval, MonthInterval, TimeOfDayInterval
Sources: `shared/values/intervals.scala`
Import: `import marcel.values.*`
Declares: IntervalError, IntervalEnd, DateTimeInterval, DateInterval, MonthInterval, TimeOfDayInterval

## `framework/api-cheatsheet/server.md`
Command handlers, file uploads, server queries, live queries, TypedDb reads, entity history, migrations, AppTime, inbound webhooks
Sources: `jvm/handlers/CommandHandler.scala`, `jvm/platform/StoredFileRefPlatform.scala`, `jvm/handlers/FileUpload.scala`, `shared/read/QuerySpec.scala`, `jvm/handlers/ServerQueryHandler.scala`, `shared/read/LiveQuerySpec.scala`, `jvm/handlers/LiveQueryHandler.scala`, `shared/read/TypedDb.scala`, `shared/read/RowTerm.scala`, `shared/read/Slice.scala`, `jvm/platform/PartialEntityViewPlatform.scala`, `shared/read/EntityHistory.scala`, `shared/async/asyncAuthority.scala`, `shared/read/queries.scala`, `shared/evolution/Migration.scala`, `shared/evolution/migrations.scala`, `shared/core/AppTime.scala`, `jvm/webhooks/WebhookHandler.scala`, `jvm/webhooks/WebhookVerifier.scala`, `jvm/webhooks/WebhookChallenge.scala`
Import: `import marcel.handlers.*`, `import marcel.entity.*`, `import marcel.read.*`, `import marcel.async.*`, `import marcel.evolution.*`, `import marcel.core.*`, `import marcel.webhooks.*`
Declares: CommandHandler, PureHandler, FileUpload, QuerySpec, UnknownQueryError, ServerQueryHandler, LiveQuerySpec, LiveQueryHandler, PublicLiveQueryHandler, EntityView, TypedDb, HasHistory, DbBasis, RowFilter, RowTerm, Slice, SliceOne, PartialEntityView, HistoryEntry, EntityChange, FieldChange, RecordedTransition, ChangeOrigin, EntityHistoryError, HistoryReadFailure, HistoryReadException, AsyncWriteScope, JobPrincipal, JobPrincipalKind, QueryDecodeFailure, UnstorableRecord, QueryDiagnostics, Migration, SchemaEvolution, SchemaEvolutionStep, TransformFieldDecodeError, RenameFieldCollisionError, MigrationRegistry, EvolutionBuilder, TransformFieldPartial, AppTime, WebhookName, WebhookRequest, WebhookResult, WebhookHandler, UnknownWebhookError, WebhookVerifyError, WebhookVerifier, WebhookChallengeOutcome, WebhookChallenge

## `framework/api-cheatsheet/access.md`
Access rules, read policy and ReadPredicate (scopes, row visibility), write policy (ownedBy)
Sources: `shared/policy/access.scala`, `shared/policy/ReadPolicy.scala`, `shared/policy/ReadPredicate.scala`, `shared/policy/writePolicy.scala`
Import: `import marcel.policy.*`
Declares: AccessCtx, CommandAccessCtx, AccessRule, RowKey, DbPatch, DependencyHop, DependencyPath, ReadRule, Invalidation, ReadRuleEntry, ReadRules, ReadPolicy, ReadPredicate, WriteVerb, WriteRule, WriteRuleEntry, WriteRules, WriteRowGate

## `framework/api-cheatsheet/rules.md`
Writer rules: invariants, write constraints, workflows, temporal rules
Sources: `shared/rules/Invariants.scala`, `shared/rules/WriteConstraints.scala`, `shared/rules/workflow.scala`, `shared/rules/WorkflowCommands.scala`, `shared/rules/TemporalRules.scala`
Import: `import marcel.rules.*`
Declares: GroupKey, CompiledInvariant, InvariantEntry, AggregateViolation, AggregateEntry, InvariantSet, Invariant, AggregateBuilder, NoOverlapBuilder, Invariants, MutationVerb, WriteConstraintMetadata, WriteConstraintContext, WriteConstraint, WriteConstraintSet, WriteConstraints, TransitionDef, WorkflowDef, EntityWorkflow, WorkflowTransition, Transitions, Workflow, TransitionArgs, WorkflowCommands, TemporalField, TemporalStep, Step, AlreadyPast, TemporalRule, AtBuilder, TemporalRuleBuilder, TemporalRuleTerminal, TemporalRuleGroup, TemporalRuleSet, TemporalRules

## `framework/api-cheatsheet/pages.md`
Page wiring: MarcelTyrianApp, PageModel, PageEffect, routes and links, handles, UI messages
Sources: `js/shell/MarcelTyrianApp.scala`, `js/page/PageModel.scala`, `js/page/PageEffect.scala`, `js/page/Link.scala`, `js/platform/StoredFileRefPlatform.scala`, `js/page/DownloadFile.scala`, `shared/routes/urlRoutes.scala`, `shared/routes/PublicPages.scala`, `js/page/StaticViews.scala`, `js/page/ActionHandle.scala`, `js/page/QueryHandle.scala`, `js/page/Live.scala`, `js/page/ConfirmedCommand.scala`, `js/shell/AppViewMsg.scala`
Import: `import marcel.shell.*`, `import marcel.page.*`, `import marcel.entity.*`, `import marcel.routes.*`
Declares: MarcelTyrianApp, PageModel, PageEffect, LinkTarget, NavigationTarget, Link, NavLink, TextMediaType, BinaryMediaType, DownloadContent, DownloadFile, UrlArg, HoleSpec, Pattern1, Pattern2, Pattern3, InternalUrl, PageCase, RouteEntry, Route, RouteFor, Route0, ParameterizedRoute, Route1, Route2, Route3, Routes, PageText, PageImage, PageInfo, PageSubject, PublicPageEntry, DescribedPage, UndescribedPage, StaticPage, StaticUrl, PublicPages, StaticView, StaticViews, ActionHandle, QueryHandle, Live, ConfirmedCommand, AppViewMsg

## `framework/api-cheatsheet/ui.md`
marcel.ui components: buttons, inputs, command palette, charts, layout
Sources: `js/ui/htmlEmpty.scala`, `js/ui/Button.scala`, `js/ui/ButtonLink.scala`, `js/ui/Input.scala`, `js/ui/Command.scala`, `js/ui/chart.scala`, `js/ui/Sidebar.scala`
Import: `import marcel.ui.*`
Declares: ButtonVariant, ButtonSize, ButtonType, Button, ButtonLink, InputType, Input, Command, CommandGroup, CommandItem, CommandSeparator, CommandEmpty, CommandShortcut, CommandFuzzy, ChartSeries, BarChart, LineChart, PieSlice, PieChart, DonutChart, SidebarState, SidebarSide, SidebarMenuButtonSize, SidebarProvider, Sidebar, SidebarHeader, SidebarContent, SidebarFooter, SidebarSeparator, SidebarGroup, SidebarGroupLabel, SidebarGroupContent, SidebarMenu, SidebarMenuItem, SidebarMenuButton, SidebarMenuSub, SidebarMenuSubItem, SidebarMenuSubButton, SidebarMenuSubLink, SidebarTrigger, SidebarInset

## `framework/api-cheatsheet/typed-inputs.md`
marcel.ui typed inputs: number, date, month, week, date-time, money, time, color, file and intervals
Sources: `js/ui/NumberInput.scala`, `shared/forms/NumberDraft.scala`, `js/ui/DateInput.scala`, `js/ui/WeekInput.scala`, `shared/forms/WeekDraft.scala`, `js/ui/MoneyInput.scala`, `js/ui/TimeInput.scala`, `js/ui/ColorInput.scala`, `shared/forms/FileContent.scala`, `shared/forms/FileInputError.scala`, `js/ui/FileInput.scala`, `shared/forms/intervalForm.scala`, `js/ui/IntervalInput.scala`
Import: `import marcel.ui.*`, `import marcel.forms.*`
Declares: NumberStep, NumberHints, NumberInput, NumberInputError, NumberDraft, DateInput, MonthInput, DateTimeInput, WeekInput, WeekDraft, MoneyInput, TimeInput, ColorInput, FileContent, FileInputError, FileInput, IntervalEndpoint, FieldDraft, SingleDraft, IntervalInputEvent, DateTimeIntervalInput, DateIntervalInput, MonthIntervalInput, TimeOfDayIntervalInput

## `framework/api-cheatsheet/forms.md`
Command forms: CommandFormHandle, the state every FormUi field reads and updates
Sources: `js/page/CommandFormHandle.scala`, `shared/forms/FormPath.scala`, `shared/forms/FormSchema.scala`
Import: `import marcel.page.*`, `import marcel.forms.*`
Declares: CommandFormHandle, FieldChoices, FormPath, FormSchema, LowPriorityFormSchema

## `framework/api-cheatsheet/form-fields.md`
FormUi: command-form fields bound to a CommandFormHandle, with errors and submit
Sources: `js/ui/FormUi.scala`
Import: `import marcel.ui.*`
Declares: SelectChoice, EnumField, FormUi

## `framework/api-cheatsheet/hatches.md`
The two escape hatches out of page code: imperative widgets and ports
Sources: `js/interop/ImperativeWidget.scala`, `js/interop/ports.scala`, `js/interop/ClipboardPort.scala`, `js/interop/ElementPort.scala`, `js/interop/ViewportResizePort.scala`, `js/interop/KeyPressPort.scala`
Import: `import marcel.interop.*`
Declares: WidgetTagName, WidgetData, ImperativeWidget, Widget, PortName, RequestPort, SubscriptionPort, ClipboardCommand, ClipboardFailure, ClipboardReply, ClipboardPort, ElementCommand, ElementReply, ElementPort, ViewportSize, ViewportResizePort, KeyPress, KeyPressPort
