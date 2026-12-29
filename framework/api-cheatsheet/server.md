# Framework API cheat-sheet: server (GENERATED — do not edit by hand)

_Command handlers, file uploads, server queries, live queries, TypedDb reads, entity history, migrations, AppTime, inbound webhooks_

Import: `import marcel.handlers.*`, `import marcel.entity.*`, `import marcel.read.*`, `import marcel.async.*`, `import marcel.evolution.*`, `import marcel.core.*`, `import marcel.webhooks.*`

Public signatures extracted by `framework/scripts/gen-api-cheatsheet.py`; private
implementation aliases are expanded to their public types. The index of every area is
`../API-CHEATSHEET.md`.

## `framework/jvm/handlers/CommandHandler.scala`
_CommandHandler / PureHandler / handle signature_

```scala
package marcel.handlers

abstract class CommandHandler[-S, -AuthContext, -Ports, A, P](
    val spec: CommandSpec[S, AuthContext, A, P]
)(using
    argsValidator: MarcelValidator[A]
) extends CommandSpec[S, AuthContext, A, P](...)(...):
  def validate(args: A, db: TypedDb[S], clock: Clock): List[OperationError] = …
  def optimisticHint(args: A, db: TypedDb[S]): List[EventDraft] = …
  def access: AccessRule[S, AuthContext, A, P] = …
  final def serializationKeyFromJson(argsJson: Json): Option[String]
  def handle(args: A, proof: P, ports: Ports)(using
      db: TypedDb[S]
  ): Either[OperationError, List[EventDraft]]
  final def handleOn(
      db: TypedDb[Any],
      args: A,
      actor: Option[User],
      ports: Ports,
      clock: Clock,
      authContext: AuthContext
  ): Either[OperationError, List[EventDraft]]
  final def handleOnErrors(
      db: TypedDb[Any],
      args: A,
      actor: Option[User],
      ports: Ports,
      clock: Clock,
      authContext: AuthContext
  ): Either[List[OperationError], List[EventDraft]]
  final def handleFromJson(
      db: TypedDb[Any],
      argsJson: Json,
      actor: Option[User],
      ports: Ports,
      clock: Clock,
      authContext: AuthContext
  ): Either[OperationError, List[EventDraft]]
  final def handleFromJsonErrors(
      db: TypedDb[Any],
      argsJson: Json,
      actor: Option[User],
      ports: Ports,
      clock: Clock,
      authContext: AuthContext
  ): Either[List[OperationError], List[EventDraft]]
def pureHandler[S, AuthContext, A](
    s: CommandSpec[S, AuthContext, A, Any]
): CommandHandler[S, AuthContext, Any, A, Any]
abstract class PureHandler[S, AuthContext, A](commandSpec: CommandSpec[S, AuthContext, A, Any])(
    using argsValidator: MarcelValidator[A]
) extends CommandHandler[S, AuthContext, Any, A, Any](...):
  final def handle(args: A, proof: Any, ports: Any)(using
      db: TypedDb[S]
  ): Either[OperationError, List[EventDraft]]
```

## `framework/jvm/platform/StoredFileRefPlatform.scala`
_StoredFileRef.upload — a handler declares a file to store_

```scala
package marcel.platform

trait StoredFileRefPlatform:
  def upload(content: FileContent): FileUpload = …
```

## `framework/jvm/handlers/FileUpload.scala`
_FileUpload — the file and draft StoredFileRef.upload returns_

```scala
package marcel.handlers

final case class FileUpload private[marcel] (...)
```

## `framework/shared/read/QuerySpec.scala`
_QuerySpec — a server query's args, result and access rule_

```scala
package marcel.read

trait QuerySpec[-S, -AuthContext, A, +P, R](using
    val argsEncoder: io.circe.Encoder[A],
    val argsDecoder: io.circe.Decoder[A],
    val resultEncoder: io.circe.Encoder[R],
    val resultDecoder: io.circe.Decoder[R]
):
  def name: QueryName = …
  def access: AccessRule[S, AuthContext, A, P]
  final def prove(
      args: A,
      actor: Option[User],
      db: TypedDb[S],
      authContext: AuthContext
  ): Either[List[OperationError], P]
  final def authorize(
      args: A,
      actor: Option[User],
      db: TypedDb[S],
      authContext: AuthContext
  ): List[OperationError]
  final def canRun(
      args: A,
      actor: Option[User],
      db: TypedDb[S],
      authContext: AuthContext
  ): Boolean
final case class UnknownQueryError(query: QueryName)
    extends MarcelError(...)
```

## `framework/jvm/handlers/ServerQueryHandler.scala`
_ServerQueryHandler — the server-query `run` signature_

```scala
package marcel.handlers

abstract class ServerQueryHandler[-S, -AuthContext, -Ports, A, P, R](
    val spec: QuerySpec[S, AuthContext, A, P, R]
)(using
    argsValidator: MarcelValidator[A]
) extends QuerySpec[S, AuthContext, A, P, R](...):
  protected given readEffectCapability: marcel.effects.ReadEffect = …
  def access: AccessRule[S, AuthContext, A, P] = …
  def run(args: A, proof: P, ports: Ports)(using
      db: TypedDb[S]
  ): Either[OperationError, R]
  final def runOnErrors(
      db: TypedDb[Any],
      args: A,
      actor: Option[User],
      ports: Ports,
      authContext: AuthContext
  ): Either[List[OperationError], Json]
  final def runFromJsonErrors(
      db: TypedDb[Any],
      argsJson: Json,
      actor: Option[User],
      ports: Ports,
      authContext: AuthContext
  ): Either[List[OperationError], Json]
```

## `framework/shared/read/LiveQuerySpec.scala`
_LiveQuerySpec — a live query's args, result and access rule_

```scala
package marcel.read

trait LiveQuerySpec[-S, -AuthContext, A, +P, R](using
    val argsEncoder: Encoder[A],
    val argsDecoder: Decoder[A],
    val resultEncoder: Encoder[R],
    val resultDecoder: Decoder[R]
):
  def name: QueryName = …
  def access: AccessRule[S, AuthContext, A, P]
```

## `framework/jvm/handlers/LiveQueryHandler.scala`
_LiveQueryHandler — the live-query `run` signature_

```scala
package marcel.handlers

abstract class LiveQueryHandler[-S, -AuthContext, A, P, R](
    val spec: LiveQuerySpec[S, AuthContext, A, P, R]
):
  def run(args: A, proof: P)(using db: TypedDb[S]): R
abstract class PublicLiveQueryHandler[-S, -AuthContext, A, R](
    publicSpec: LiveQuerySpec[S, AuthContext, A, Unit, R]
) extends LiveQueryHandler[S, AuthContext, A, Unit, R](...):
  def run(args: A)(using db: TypedDb[S]): R
  final def run(args: A, proof: Unit)(using db: TypedDb[S]): R
```

## `framework/shared/read/TypedDb.scala`
_TypedDb[Schema] — the typed read API handed to handlers/pages_

```scala
package marcel.read

final class EntityView[A] private[marcel] (...):
  val db: RawDb
  def all: List[A]
  def find(ref: RefTo[A]): Option[A]
  def findByRef(ref: Ref): Option[A]
  def where(filter: RowFilter[A]): List[A]
  def count: Int
  def count(filter: RowFilter[A]): Int
  def findOrReject(ref: RefTo[A], code: String): Either[OperationError, A]
  def findOrReject(
      ref: RefTo[A],
      code: String,
      reason: CopyText[EmptyTuple]
  ): Either[OperationError, A]
  def findOrRejectWith(
      ref: RefTo[A],
      code: String,
      reason: Message
  ): Either[OperationError, A]
  def findByRefOrReject(ref: Ref, code: String): Either[OperationError, A]
  def findByRefOrReject(
      ref: Ref,
      code: String,
      reason: CopyText[EmptyTuple]
  ): Either[OperationError, A]
  def findOrReject(ref: RefTo[A], err: => OperationError): Either[OperationError, A]
  def findByRefOrReject(ref: Ref, err: => OperationError): Either[OperationError, A]
  def requireExists(ref: RefTo[A], err: => OperationError): Either[OperationError, Unit]
  def requireExistsByRef(ref: Ref, err: => OperationError): Either[OperationError, Unit]
  def firstOrReject(code: String, reason: CopyText[EmptyTuple])(
      filter: RowFilter[A]
  ): Either[OperationError, A]
  def firstOrReject(code: String, reason: Message)(
      filter: RowFilter[A]
  ): Either[OperationError, A]
  inline def referencing[T](inline selector: A => RefTo[T], target: RefTo[T]): List[A]
  inline def referencing[T](inline selector: A => Option[RefTo[T]], target: RefTo[T]): List[A]
  def referencingByField(fieldName: String, target: Ref): List[A]
  def history(ref: RefTo[A])(using HasHistory[A]): SliceOne[NonEmptyList[HistoryEntry[A]]]
  def entityDef: EntityDef[A]
object EntityView extends EntityViewPlatform
class TypedDb[+S] private[marcel] (...) extends scala.Dynamic:
  def rawDb: RawDb
  def basis: DbBasis
  def view[A](using ed: EntityDef[A]): EntityView[A]
  def as[T]: TypedDb[T]
  transparent inline def selectDynamic(name: String): Any
object TypedDb:
  def detached[S](rows: RawDb): TypedDb[S]
type HasHistory[A] = NotGiven[A <:< (TrackedJob | TrackedEffect)]
enum DbBasis:
  case At private[marcel] (cursor: EventId)
  case Detached
```

## `framework/shared/read/RowTerm.scala`
_RowFilter — what a `where` filter can say about a row's columns_

```scala
package marcel.read

type RowFilter[Row] = RowColumns[Row] => RowTerm[Row, Boolean]
final class RowTerm[Row, V] private[read] (...):
  def ==[Other](other: Other)(using equality: RowEquality[V, Other]): RowTerm[Row, Boolean]
  def !=[Other](other: Other)(using RowEquality[V, Other]): RowTerm[Row, Boolean]
object RowTerm:
  given [Row, V]: CanEqual[RowTerm[Row, V], RowTerm[Row, V]]
  extension [Row](left: Condition[Row])
    def &&(right: Condition[Row]): Condition[Row]
    def ||(right: Condition[Row]): Condition[Row]
    def unary_! : Condition[Row]
  extension [Row, V](term: RowTerm[Row, V])
    def in(values: Iterable[V])(using form: StoredForm[V]): Condition[Row]
    def <(bound: V)(using NumberForm[V]): Condition[Row]
    def <=(bound: V)(using NumberForm[V]): Condition[Row]
    def >(bound: V)(using NumberForm[V]): Condition[Row]
    def >=(bound: V)(using NumberForm[V]): Condition[Row]
    def isBefore(bound: V)(using TimeForm[V]): Condition[Row]
    def isAfter(bound: V)(using TimeForm[V]): Condition[Row]
  extension [Row, V, Raw](term: RowTerm[Row, V])(using form: PrimitiveForm[V, Raw])
    def value: RowTerm[Row, Raw]
  extension [Row, V](term: RowTerm[Row, V])(using form: DurationForm[V])
    def millis: RowTerm[Row, Long]
  extension [Row](term: RowTerm[Row, String])
    def startsWith(prefix: String): Condition[Row]
    def endsWith(suffix: String): Condition[Row]
    def contains(part: String): Condition[Row]
    def isEmpty: Condition[Row]
    def nonEmpty: Condition[Row]
  extension [Row, V](term: RowTerm[Row, Option[V]])
    def isEmpty: Condition[Row]
    def isDefined: Condition[Row]
    def nonEmpty: Condition[Row]
    def contains(value: V)(using RowEquality[V, V]): Condition[Row]
    def exists(test: RowTerm[Row, V] => Condition[Row]): Condition[Row]
    def forall(test: RowTerm[Row, V] => Condition[Row]): Condition[Row]
```

## `framework/shared/read/Slice.scala`
_PartialEntityView and slice results for @unbounded entity reads_

```scala
package marcel.read

enum Slice[+A]:
  case Pending
  case Ready(rows: List[A])
  def fold[B](whilePending: => B)(ready: List[A] => B): B
  def isReady: Boolean
  def rowsOrEmpty: List[A]
  def map[B](f: A => B): Slice[B]
enum SliceOne[+A]:
  case Pending
  case Found(value: A)
  case Absent
  def fold[B](whilePending: => B)(found: A => B, absent: => B): B
  def toOption: Option[A]
  def map[B](f: A => B): SliceOne[B]
final class PartialEntityView[A] private[marcel] (...):
  inline def referencing[B](inline refField: A => RefTo[B], ref: RefTo[B]): Slice[A]
  def referencingByField(field: String, ref: Ref): Slice[A]
  def latest(n: Int): Slice[A]
  def find(ref: RefTo[A]): SliceOne[A]
  def history(ref: RefTo[A])(using HasHistory[A]): SliceOne[NonEmptyList[HistoryEntry[A]]]
  def entityDef: EntityDef[A]
object PartialEntityView extends PartialEntityViewPlatform
```

## `framework/jvm/platform/PartialEntityViewPlatform.scala`
_JVM-only reads: readHistory, and the full scan API of an @unbounded entity_

```scala
package marcel.platform

trait PartialEntityViewPlatform:
  extension [A](view: PartialEntityView[A])
    def asFull: EntityView[A]
    def readHistory(ref: RefTo[A])(using HasHistory[A]): List[HistoryEntry[A]]
    def all: List[A]
    def where(filter: RowFilter[A]): List[A]
    def count: Int
    def count(filter: RowFilter[A]): Int
    def findByRef(ref: Ref): Option[A]
    def findOrReject(ref: RefTo[A], code: String): Either[OperationError, A]
    def findOrReject(
        ref: RefTo[A],
        code: String,
        reason: CopyText[EmptyTuple]
    ): Either[OperationError, A]
    def findByRefOrReject(ref: Ref, code: String): Either[OperationError, A]
    def findByRefOrReject(
        ref: Ref,
        code: String,
        reason: CopyText[EmptyTuple]
    ): Either[OperationError, A]
    def findOrReject(ref: RefTo[A], err: => OperationError): Either[OperationError, A]
    def requireExists(ref: RefTo[A], err: => OperationError): Either[OperationError, Unit]
    def firstOrReject(code: String, reason: CopyText[EmptyTuple])(
        filter: RowFilter[A]
    ): Either[OperationError, A]
trait EntityViewPlatform:
  extension [A](view: EntityView[A])
    def readHistory(ref: RefTo[A])(using HasHistory[A]): List[HistoryEntry[A]]
```

## `framework/shared/read/EntityHistory.scala`
_HistoryEntry, EntityChange, ChangeOrigin: one record's history_

```scala
package marcel.read

final case class HistoryEntry[E](
    event: EventId,
    txn: TxnId,
    at: Instant,
    origin: ChangeOrigin,
    change: EntityChange[E],
    transitions: List[RecordedTransition[E]]
)
object HistoryEntry:
  extension [E](history: List[HistoryEntry[E]])
    def versions: List[E]
enum EntityChange[E]:
  case Created(after: E)
  case Updated(before: E, after: E)
  case Deleted(before: E)
  def changed[A](field: E => A): Option[FieldChange[A]]
final case class FieldChange[A](before: A, after: A)
enum RecordedTransition[E]:
  case Declared(transition: WorkflowTransition[E, ?])
  case Undeclared(name: String)
enum ChangeOrigin:
  case Command(name: CommandName, actor: Option[RefTo[User]])
  case Async(principal: JobPrincipal)
  case Migration(name: String)
  case DirectAppend
enum EntityHistoryError:
  case MissingOrigin(txn: TxnId, causation: CausationId)
  case UndecodableVersion(event: EventId, cause: QueryDecodeFailure)
  case UndecodableMigrationRecord(event: EventId, cause: QueryDecodeFailure)
  case UndecodableJobRecord(causation: CausationId, cause: QueryDecodeFailure)
  case FoldFailed(cause: Throwable)
enum HistoryReadFailure:
  case Detached
  case Ephemeral(entity: EntityName)
  case NoLog
  case Unreadable(cause: Throwable)
  case Corrupted(error: EntityHistoryError)
final class HistoryReadException private[marcel] (...) extends IllegalStateException(...)
```

## `framework/shared/async/asyncAuthority.scala`
_JobPrincipal — who async work runs as (ChangeOrigin.Async)_

```scala
package marcel.async

final case class AsyncWriteScope(
    entities: Set[EntityName] = Set.empty,
    appEvents: Set[String] = Set.empty,
    effects: Set[String] = Set.empty,
    jobs: Set[String] = Set.empty
) derives MarcelCodec:
  def intersect(other: AsyncWriteScope): AsyncWriteScope
  def permitsEntity(entity: EntityName): Boolean
  def permitsAppEvent(eventType: String): Boolean
  def permitsEffect(effectType: String): Boolean
  def permitsJob(jobType: String): Boolean
object AsyncWriteScope:
  val none: AsyncWriteScope
  def ofEntities(names: EntityName*): AsyncWriteScope
enum JobPrincipal derives MarcelCodec:
  case Actor(actor: Option[RefTo[User]])
  case System(scope: AsyncWriteScope)
object JobPrincipal:
  val anonymous: JobPrincipal
  val unprivilegedSystem: JobPrincipal
enum JobPrincipalKind derives MarcelCodec:
  case Actor, System
```

## `framework/shared/read/queries.scala`
_Typed query extensions on RawDb_

```scala
package marcel.read

final case class QueryDecodeFailure(cause: DecodingFailure)
enum UnstorableRecord:
  case Undecodable(cause: QueryDecodeFailure)
  case CodecThrew(error: Throwable)
  case EncodedToNoObject
  case ValueLost(field: String)
  case ValueUnheld(field: String)
extension (db: RawDb)
  def all[A](ed: EntityDef[A]): List[EntityRecord[A]]
  def find[A](ed: EntityDef[A], ref: Ref): Option[A]
  def findByRefTo[A](ed: EntityDef[A], ref: RefTo[A]): Option[A]
  def where[A](ed: EntityDef[A])(p: A => Boolean): List[EntityRecord[A]]
  def count[A](ed: EntityDef[A])(p: A => Boolean = (_: A) => true): Int
  def findOrReject[A](
      ed: EntityDef[A],
      ref: Ref,
      code: String,
      reason: Option[Message] = None
  ): Either[OperationError, A]
  def findByRefToOrReject[A](
      ed: EntityDef[A],
      ref: RefTo[A],
      code: String,
      reason: Option[Message] = None
  ): Either[OperationError, A]
  def firstOrReject[A](ed: EntityDef[A], code: String, reason: Message)(
      p: A => Boolean
  ): Either[OperationError, EntityRecord[A]]
extension (m: Map[String, Json])
  def as[A](using d: Decoder[A]): Either[QueryDecodeFailure, A]
object QueryDiagnostics:
  def report(msg: String): Unit
```

## `framework/shared/evolution/Migration.scala`
_Migration — one dated data migration_

```scala
package marcel.evolution

trait Migration[S]:
  def date: LocalDate
  def slug: String
  final def name: String
  def schemaEvolutions: List[SchemaEvolution] = …
  def asyncWriteScope: AsyncWriteScope = …
  protected final def scopeGrant: ScopeGrant
  def run(using
      db: TypedDb[S],
      clock: marcel.effects.Clock,
      random: marcel.effects.Random,
      cap: marcel.effects.ReadEffect
  ): List[EventDraft] = …
  inline protected final def stableRef[E](inline slot: String): RefTo[E]
```

## `framework/shared/evolution/migrations.scala`
_MigrationRegistry / SchemaEvolution API_

```scala
package marcel.evolution

case class SchemaEvolution(
    entity: EntityName,
    steps: List[SchemaEvolutionStep]
)
enum SchemaEvolutionStep:
  case AddField(name: String, default: Json)
  case RemoveField(name: String)
  case RenameField(from: String, to: String)
  case TransformField(name: String, f: Json => Json)
  case Custom(transform: Map[String, Json] => Map[String, Json])
final case class TransformFieldDecodeError(detail: String)
    extends MarcelError(...)
final case class RenameFieldCollisionError(detail: String)
    extends MarcelError(...)
final case class MigrationRegistry(byEntity: Map[EntityName, List[SchemaEvolution]]):
  def currentVersionOf(entity: EntityName): Version
  def evolutionsFor(entity: EntityName): List[SchemaEvolution]
object MigrationRegistry:
  val empty: MigrationRegistry
  def fromMigrations(migrations: List[Migration[?]]): MigrationRegistry
final class EvolutionBuilder[E](
    val entity: EntityName,
    val steps: List[SchemaEvolutionStep] = Nil
):
  def append(step: SchemaEvolutionStep): EvolutionBuilder[E]
  def build: SchemaEvolution
  inline def addField[T](inline name: String, default: T): EvolutionBuilder[E]
  inline def removeField(inline name: String): EvolutionBuilder[E]
  inline def renameField(inline from: String, inline to: String): EvolutionBuilder[E]
  inline def transformField[OldT]: TransformFieldPartial[E, OldT]
  def custom(fn: Map[String, io.circe.Json] => Map[String, io.circe.Json]): EvolutionBuilder[E]
final class TransformFieldPartial[E, OldT](val builder: EvolutionBuilder[E]):
  inline def apply[NewT](
      inline name: String,
      transform: OldT => NewT
  ): EvolutionBuilder[E]
object TransformFieldPartial:
  inline def transformFieldMacroImpl[E, OldT, NewT](
      inline b: EvolutionBuilder[E],
      inline name: String,
      inline transform: OldT => NewT
  ): EvolutionBuilder[E]
def evolutionFor[E](using ed: EntityDef[E]): EvolutionBuilder[E]
object EvolutionBuilder:
  inline def addFieldMacroImpl[E, T](
      inline b: EvolutionBuilder[E],
      inline name: String,
      default: T
  ): EvolutionBuilder[E]
```

## `framework/shared/core/AppTime.scala`
_AppTime — the app time zone and date/time conversions; read the current instant from Clock_

```scala
package marcel.core

object AppTime:
  val zone: ZoneOffset
  def today(): LocalDate
  def toLocal(instant: Instant): LocalDateTime
  def formatLocal(instant: Instant, fmt: DateTimeFormatter): String
```

## `framework/jvm/webhooks/WebhookHandler.scala`
_WebhookHandler / WebhookRequest / WebhookResult (inbound webhooks)_

```scala
package marcel.webhooks

opaque type WebhookName
object WebhookName:
  def apply(s: String): WebhookName
  extension (n: WebhookName) def value: String
final case class WebhookRequest(
    rawBody: Array[Byte],
    headers: Map[String, String],
    query: Map[String, String]
):
  def header(name: String): Option[String]
  lazy val bodyString: String
  lazy val bodyJson: Either[OperationError, Json]
object WebhookRequest:
  def of(
      rawBody: Array[Byte],
      headers: List[(String, String)],
      query: Map[String, String]
  ): WebhookRequest
final case class WebhookResult(status: Int, body: Json)
object WebhookResult:
  val ok: WebhookResult
  def permanent(errors: List[OperationError]): WebhookResult
  def retryable(errors: List[OperationError]): WebhookResult
abstract class WebhookHandler[-S, -Ports](nameRaw: String):
  val name: WebhookName = …
  def asyncWriteScope: AsyncWriteScope = …
  def verify: WebhookVerifier
  def challenge: WebhookChallenge = …
  def dedupeKey(req: WebhookRequest): Option[String] = …
  def handle(req: WebhookRequest, ports: Ports)(using
      db: TypedDb[S]
  ): Either[OperationError, List[EventDraft]]
  def rejected(errors: List[OperationError]): WebhookResult = …
  def accepted: WebhookResult = …
  protected given readEffectCapability: marcel.effects.ReadEffect = …
  final def handleOn(
      db: TypedDb[Any],
      req: WebhookRequest,
      ports: Ports
  ): Either[List[OperationError], List[EventDraft]]
final case class UnknownWebhookError(webhook: WebhookName)
    extends RuntimeException(...)
```

## `framework/jvm/webhooks/WebhookVerifier.scala`
_WebhookVerifier catalog (stripe/github/slack/svix/…)_

```scala
package marcel.webhooks

enum WebhookVerifyError:
  case InvalidSignature(detail: String)
  case MissingSecret(secretName: String)
trait WebhookVerifier:
  def check(req: WebhookRequest): Either[WebhookVerifyError, Unit]
object WebhookVerifier:
  enum SignatureEncoding:
    case Hex, Base64Enc
  val none: WebhookVerifier
  def custom(fn: WebhookRequest => Either[WebhookVerifyError, Unit]): WebhookVerifier
  def stripe(secret: Secret, tolerance: FiniteDuration = 5.minutes): WebhookVerifier
  def github(secret: Secret): WebhookVerifier
  def meta(secret: Secret): WebhookVerifier
  def slack(secret: Secret, tolerance: FiniteDuration = 5.minutes): WebhookVerifier
  def shopify(secret: Secret): WebhookVerifier
  def svix(secret: Secret, tolerance: FiniteDuration = 5.minutes): WebhookVerifier
  def resend(secret: Secret, tolerance: FiniteDuration = 5.minutes): WebhookVerifier
  def mercadoPago(secret: Secret, tolerance: FiniteDuration = 5.minutes): WebhookVerifier
  def hmacSha256(
      header: String,
      secret: Secret,
      encoding: SignatureEncoding = SignatureEncoding.Hex,
      prefix: String = ""
  ): WebhookVerifier
  def hmacSha1(
      header: String,
      secret: Secret,
      encoding: SignatureEncoding = SignatureEncoding.Hex,
      prefix: String = ""
  ): WebhookVerifier
  def secretToken(header: String, secret: Secret): WebhookVerifier
  def secretTokenQuery(param: String, secret: Secret): WebhookVerifier
```

## `framework/jvm/webhooks/WebhookChallenge.scala`
_WebhookChallenge catalog (Meta hub.challenge / Slack url_verification registration)_

```scala
package marcel.webhooks

enum WebhookChallengeOutcome:
  case NotAChallenge
  case Answer(body: String)
  case Rejected(detail: String)
  case Malformed(detail: String)
  case MissingSecret(secretName: String)
enum WebhookChallenge:
  case NoChallenge
  case MetaHub(verifyToken: Secret)
  case SlackUrlVerification
object WebhookChallenge:
  val none: WebhookChallenge
  def metaHub(verifyToken: Secret): WebhookChallenge
  val slackUrlVerification: WebhookChallenge
  def answerGet(challenge: WebhookChallenge, req: WebhookRequest): WebhookChallengeOutcome
  def answerPost(challenge: WebhookChallenge, req: WebhookRequest): WebhookChallengeOutcome
  def schemaHandshake(challenge: WebhookChallenge): SchemaWebhookHandshake
  def canAnswerGet(challenge: WebhookChallenge): Boolean
```

