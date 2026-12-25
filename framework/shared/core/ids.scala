package marcel.core

import io.circe.{Decoder, DecodingFailure, Encoder, Json, KeyDecoder, KeyEncoder}

opaque type EntityName = String
object EntityName:
  def apply(s: String): EntityName = s
  extension (n: EntityName) def value: String = n
  given Encoder[EntityName] = Encoder[String].contramap(_.value)
  given Decoder[EntityName] = Decoder[String].map(apply)
  given KeyEncoder[EntityName] = KeyEncoder[String].contramap(_.value)
  given KeyDecoder[EntityName] = KeyDecoder[String].map(apply)
  given Ordering[EntityName] = Ordering[String]

/** The SIMPLE type name of a Scala 3 `enum` (`"BookingStatus"`), as opposed to one of its case
  * names (`"AwaitingPayment"`). Both are strings on the wire and both travel together — through
  * `FieldDef.Enum`, `EnumCopy`, and the translation catalog's `enums.<enumName>.<caseName>` section
  * — so the type keeps them from being swapped.
  */
opaque type EnumName = String
object EnumName:
  def apply(s: String): EnumName = s
  extension (n: EnumName) def value: String = n
  given Encoder[EnumName] = Encoder[String].contramap(_.value)
  given Decoder[EnumName] = Decoder[String].map(apply)
  given KeyEncoder[EnumName] = KeyEncoder[String].contramap(_.value)
  given KeyDecoder[EnumName] = KeyDecoder[String].map(apply)
  given Ordering[EnumName] = Ordering[String]

opaque type Ref = String
object Ref:
  def apply(s: String): Ref = s
  extension (r: Ref) def value: String = r
  given Encoder[Ref] = Encoder[String].contramap(_.value)
  given Decoder[Ref] = Decoder[String].map(apply)
  given KeyEncoder[Ref] = KeyEncoder[String].contramap(_.value)
  given KeyDecoder[Ref] = KeyDecoder[String].map(apply)
  given Ordering[Ref] = Ordering[String]

/** Phantom-typed entity reference. `RefTo[User]` is a UUIDv7 string at runtime, but at compile time
  * the type system tracks which entity this ref targets. Lets `db.users.find(project.ownerId)` work
  * while making `db.projects.find(project.ownerId)` a type error.
  *
  * Erased to plain String; `toRef` converts to the unphantomed `Ref` when crossing into untyped
  * framework code (Event payloads, JSONL log).
  */
opaque type RefTo[E] = String
object RefTo:
  def apply[E](s: String): RefTo[E] = s
  extension [E](r: RefTo[E])
    def value: String = r
    def toRef: Ref = Ref(r)
  given [E]: Encoder[RefTo[E]] = Encoder[String].contramap(_.value)
  given [E]: Decoder[RefTo[E]] = Decoder[String].map(apply)
  given [E]: Ordering[RefTo[E]] = Ordering[String]

  /** Mint a tempid for an entity that doesn't exist yet. Pass the result to
    * `EventDraft.createEntity[E](value, Some(tempRef))` and to any child draft's ref field — the
    * runtime substitutes a real UUIDv7 ref before persistence (and the optimistic preview
    * substitutes a stable `local:` ref). Each call produces a fresh, identity-equal token: two
    * calls never collide, even with the same `E`.
    *
    * Use case: a single command creates a parent and one or more children that reference it, all in
    * one atomic batch. NEVER mint a UUID by hand and NEVER add a string-key field parallel to `id`
    * — `id` is the key, and this is the idiomatic way to forward-reference an unminted entity
    * inside a batch.
    */
  def temp[E](): RefTarget[E] =
    // A random UUID, minted JS-safely. `java.util.UUID.randomUUID()` is NOT usable here: it pulls
    // in `java.security.SecureRandom`, which does not link under Scala.js, and this method is in
    // `shared/` so it cross-compiles into the optimistic preview that runs in the browser. Filling
    // the 128 bits from `scala.util.Random` (a non-crypto PRNG that links on both platforms) yields
    // an equally unique sentinel without the crypto dependency. Randomness here is replay-safe: the
    // sentinel is ephemeral — substituted to a real UUIDv7 before any event is persisted, and never
    // re-minted on replay — so it is exempt from the "use ports.random" rule that governs logged values.
    val r = scala.util.Random
    RefTarget.Pending(new TempRef[E](new java.util.UUID(r.nextLong(), r.nextLong()).toString))

/** Internal tempid token. App code never constructs or matches on this directly — it flows opaquely
  * from `RefTo.temp[E]()` through `EventDraft` builders and is substituted by the runtime /
  * optimistic preview before any event is persisted or projected.
  *
  * `sentinelId` is a stable UUID minted at construction; it lets the JSON-encoded form of a
  * `Pending` survive a round-trip through `encodeAsMap` and still be traceable back to the same
  * `TempRef` during substitution. Without it, the substitution pass could only see tempids in
  * `EntityCreated.refOverride` (the typed slot); ref-typed values inside `data: Map[String, Json]`
  * would have already been encoded to JSON and lost their identity. With it, the encoder emits an
  * unambiguous sentinel JSON object the substitution pass can detect and rewrite.
  *
  * Equality and hashing are by `sentinelId` so the substitution pass groups all references to the
  * same to-be-created entity (via `getOrElseUpdate`) into one mint.
  */
final class TempRef[E] private[marcel] (private[marcel] val sentinelId: String):
  override def hashCode(): Int = sentinelId.hashCode
  override def equals(other: Any): Boolean = other match
    case t: TempRef[?] => t.sentinelId == sentinelId
    case _ => false

/** Target of an entity reference inside an `EventDraft`: either a fully resolved ref or a tempid
  * the runtime resolves before persistence. Sealed so the substitution pass in `runtime.enrich` and
  * `Optimistic.draftsToEvents` is exhaustive — adding a new case (e.g. lookup-ref) makes the
  * compiler flag every match site.
  *
  * `Resolved` is public so the implicit `Conversion[RefTo[E], RefTarget[E]]` lifts existing refs at
  * call sites without ceremony. `Pending` is `private[marcel]` — app code can't construct one
  * directly; the only entry point is `RefTo.temp[E]()`.
  */
sealed trait RefTarget[E]
object RefTarget:
  /** JSON object key the encoder uses to mark a Pending tempid. The substitution pass (runtime +
    * optimistic) walks `data: Map[String, Json]` looking for this exact key inside a JSON object —
    * distinct from any plain ref string, so legitimate string fields can never be mistaken for
    * sentinels.
    */
  private[marcel] val SentinelKey: String = "$marcelTempRef"

  final case class Resolved[E](ref: RefTo[E]) extends RefTarget[E]
  private[marcel] final case class Pending[E](temp: TempRef[E]) extends RefTarget[E]

  /** Reduce a `RefTarget[E]` to a `RefTo[E]` for the entity-preview slot returned alongside
    * `Created[A]`. For `Resolved` it's the resolved ref; for `Pending` it's the sentinel id wrapped
    * as `RefTo[E]` — same identity as the tempid in the draft, so any same-batch reference (parent
    * + child) sees consistent values pre-substitution. Used by `EventDraftMacro` to construct the
    * preview value; not for app-author code.
    */
  def toPreviewRefTo[E](t: RefTarget[E]): RefTo[E] = t match
    case Resolved(r) => r
    case Pending(temp) => RefTo[E](temp.sentinelId)

  /** Either pass through a caller-supplied override or mint a fresh tempid (when `None`). The macro
    * wires this into both the entity preview's `id` and the draft's `refOverride`, so a caller who
    * destructures `Created(entity, draft)` can use `entity.id` as a forward reference in the same
    * batch — substitution maps every occurrence (preview, draft, child references) to a single real
    * ref at append time.
    */
  def previewIdAndDraftOverride[A](o: Option[RefTarget[A]]): (RefTo[A], Option[RefTarget[A]]) =
    o match
      case Some(t) => (toPreviewRefTo(t), Some(t))
      case None =>
        val t = RefTo.temp[A]()
        (toPreviewRefTo(t), Some(t))

  /** Lift a resolved `RefTo[E]` into `RefTarget[E]` so callers can pass either a real ref or a
    * tempid where `RefTarget` is expected.
    */
  given [E]: Conversion[RefTo[E], RefTarget[E]] = r => Resolved(r)

  /** Encoder: `Resolved(rt)` → plain JSON string (same shape as `RefTo[E]`'s encoder, so persisted
    * data after substitution is indistinguishable from a never-was-pending ref). `Pending(temp)` →
    * JSON object `{"$marcelTempRef": "<sentinelId>"}`. The substitution pass detects the object
    * shape and rewrites; nothing else in the framework or app data uses the sentinel key, so false
    * positives are impossible.
    */
  given [E]: Encoder[RefTarget[E]] = Encoder.instance {
    case Resolved(rt) => Json.fromString(rt.value)
    case Pending(temp) =>
      Json.obj(SentinelKey -> Json.fromString(temp.sentinelId))
  }

  /** Decoder: only ever sees the persisted form (post-substitution), which is always a plain
    * string. Decoding the sentinel object form would mean the substitution pass missed something —
    * fail loudly so the bug is caught at decode time rather than silently materializing a `Pending`
    * into a query result.
    */
  given [E]: Decoder[RefTarget[E]] = Decoder.instance { c =>
    c.value.asString match
      case Some(s) => Right(Resolved(RefTo[E](s)))
      case None =>
        Left(
          DecodingFailure(
            s"RefTarget must decode from a plain string (resolved ref). " +
              s"Got: ${c.value.noSpaces}. If this is a '${SentinelKey}' object, the substitution " +
              "pass failed to rewrite it before persistence.",
            c.history
          )
        )
  }

opaque type EventId = String
object EventId:
  def apply(s: String): EventId = s

  /** The cursor of an empty log, before its first event. */
  private[marcel] val logStart: EventId = ""
  extension (id: EventId) def value: String = id
  given Encoder[EventId] = Encoder[String].contramap(_.value)
  given Decoder[EventId] = Decoder[String].map(apply)

opaque type TxnId = String
object TxnId:
  def apply(s: String): TxnId = s
  extension (id: TxnId) def value: String = id
  given Encoder[TxnId] = Encoder[String].contramap(_.value)
  given Decoder[TxnId] = Decoder[String].map(apply)

opaque type CausationId = String
object CausationId:
  def apply(s: String): CausationId = s
  extension (id: CausationId) def value: String = id
  given Encoder[CausationId] = Encoder[String].contramap(_.value)
  given Decoder[CausationId] = Decoder[String].map(apply)

opaque type ClientReqId = String
object ClientReqId:
  def apply(s: String): ClientReqId = s
  def fresh(): ClientReqId =
    val rnd = scala.util.Random
    val bytes = Array.fill(16)(rnd.nextInt(256))
    bytes(6) = (bytes(6) & 0x0f) | 0x40
    bytes(8) = (bytes(8) & 0x3f) | 0x80
    val hex = bytes.map(b => f"${b & 0xff}%02x").mkString
    ClientReqId(
      s"${hex.substring(0, 8)}-${hex.substring(8, 12)}-${hex.substring(12, 16)}-${hex.substring(16, 20)}-${hex.substring(20, 32)}"
    )
  extension (id: ClientReqId) def value: String = id
  given Encoder[ClientReqId] = Encoder[String].contramap(_.value)
  given Decoder[ClientReqId] = Decoder[String].map(apply)

opaque type CommandName = String
object CommandName:
  def apply(s: String): CommandName = s
  extension (n: CommandName) def value: String = n
  given Encoder[CommandName] = Encoder[String].contramap(_.value)
  given Decoder[CommandName] = Decoder[String].map(apply)

/** Wire name of a [[QuerySpec]], served at `POST /__marcel/queries/<name>`. */
opaque type QueryName = String
object QueryName:
  def apply(s: String): QueryName = s
  extension (n: QueryName) def value: String = n
  given Encoder[QueryName] = Encoder[String].contramap(_.value)
  given Decoder[QueryName] = Decoder[String].map(apply)

opaque type Version = Int
object Version:
  def apply(v: Int): Version = v
  extension (v: Version) def value: Int = v
  given Encoder[Version] = Encoder[Int].contramap(_.value)
  given Decoder[Version] = Decoder[Int].map(apply)
  given Ordering[Version] = Ordering[Int]
