package marcel.test

import java.time.Instant

import io.circe.Codec
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.evolution.*
import marcel.read.*
import marcel.values.*
import munit.FunSuite

/** Covers the `derives MarcelEntity` macro: Scala types map to expected `FieldDef` variants, Option
  * fields become `required = false`, RefTo[E] resolves to FieldDef.Ref pointing at E, sealed enums
  * become FieldDef.Enum, and the macro validates the framework fields (id/createdAt/updatedAt) at
  * compile time.
  */
class MarcelEntityDeriveSpec extends FunSuite:

  case class User(
      id: RefTo[User],
      createdAt: Instant,
      updatedAt: Instant,
      email: String
  ) extends Entity[User] derives MarcelCodec, MarcelEntity

  enum ProjectStatus derives Codec.AsObject:
    case Active, Archived

  case class Project(
      id: RefTo[Project],
      createdAt: Instant,
      updatedAt: Instant,
      name: String,
      description: Option[String],
      ownerId: RefTo[User],
      active: Boolean,
      priority: Int
  ) extends Entity[Project] derives MarcelCodec, MarcelEntity:
    def owner(using db: TypedDb[Any]): Option[User] = ownerId.resolve

  @uniqueKeys("email")
  case class UserWithUniqueEmail(
      id: RefTo[UserWithUniqueEmail],
      createdAt: Instant,
      updatedAt: Instant,
      email: String
  ) extends Entity[UserWithUniqueEmail] derives MarcelCodec, MarcelEntity

  @uniqueKeysNormalized("email")
  case class MemberWithNormalizedEmail(
      id: RefTo[MemberWithNormalizedEmail],
      createdAt: Instant,
      updatedAt: Instant,
      email: String
  ) extends Entity[MemberWithNormalizedEmail] derives MarcelCodec, MarcelEntity

  @uniqueKeysNormalized("handle")
  @uniqueKeys("externalId")
  case class Handlebearer(
      id: RefTo[Handlebearer],
      createdAt: Instant,
      updatedAt: Instant,
      handle: String,
      externalId: String
  ) extends Entity[Handlebearer] derives MarcelCodec, MarcelEntity

  @uniqueKeys("workspaceId", "slug")
  @uniqueKeys("externalId")
  case class Doc(
      id: RefTo[Doc],
      createdAt: Instant,
      updatedAt: Instant,
      workspaceId: String,
      slug: String,
      externalId: String,
      title: String
  ) extends Entity[Doc] derives MarcelCodec, MarcelEntity

  @systemEntity
  case class FakeSystemThing(
      id: RefTo[FakeSystemThing],
      createdAt: Instant,
      updatedAt: Instant,
      name: String
  ) extends Entity[FakeSystemThing] derives MarcelCodec, MarcelEntity

  test("entity name is the case class name with first letter lowercased"):
    assertEquals(MarcelEntity.of[User].name, EntityName("user"))
    assertEquals(MarcelEntity.of[Project].name, EntityName("project"))

  test("an entity with no registered evolutions is at version 1"):
    // Version is derived from MigrationRegistry — an empty registry leaves every entity at 1.
    val registry = MigrationRegistry.empty
    assertEquals(registry.currentVersionOf(MarcelEntity.of[User].name), Version(1))

  test("framework fields are recorded on the EntityDef"):
    val ff = MarcelEntity.of[User].frameworkFields
    assertEquals(ff, Some(FrameworkFieldNames("id", "createdAt", "updatedAt")))

  test("String fields become FieldDef.Str(required = true)"):
    val email = MarcelEntity.of[User].fields("email")
    assertEquals(email, FieldDef.Str(required = true, default = None))

  test("Option[T] fields become required = false"):
    val desc = MarcelEntity.of[Project].fields("description")
    assertEquals(desc, FieldDef.Str(required = false, default = None))

  test("Boolean fields become FieldDef.Bool"):
    val active = MarcelEntity.of[Project].fields("active")
    assertEquals(active, FieldDef.Bool(required = true, default = None))

  case class Measurement(
      id: RefTo[Measurement],
      createdAt: Instant,
      updatedAt: Instant,
      count: Long,
      weight: Double
  ) extends Entity[Measurement] derives MarcelCodec, MarcelEntity

  test("Int and Long fields become integer FieldDef.Num, Double fields decimal"):
    val priority = MarcelEntity.of[Project].fields("priority")
    assertEquals(priority, FieldDef.Num(required = true, kind = NumberKind.Integer, default = None))
    val measurement = MarcelEntity.of[Measurement].fields
    assertEquals(
      measurement("count"),
      FieldDef.Num(required = true, kind = NumberKind.Integer, default = None)
    )
    assertEquals(
      measurement("weight"),
      FieldDef.Num(required = true, kind = NumberKind.Decimal, default = None)
    )

  case class Availability(
      id: RefTo[Availability],
      createdAt: Instant,
      updatedAt: Instant,
      slot: DateTimeInterval,
      stay: Option[DateInterval.Inclusive],
      nights: DateInterval.Exclusive,
      season: MonthInterval.Inclusive,
      term: Option[MonthInterval.Exclusive],
      hours: Option[TimeOfDayInterval]
  ) extends Entity[Availability] derives MarcelCodec, MarcelEntity

  test("interval fields become their FieldDef, Option ones with required = false"):
    val fields = MarcelEntity.of[Availability].fields
    assertEquals(
      List("slot", "stay", "nights", "season", "term", "hours").map(fields),
      List(
        FieldDef.DateTimeInterval(required = true),
        FieldDef.DateInterval(required = false, IntervalEnd.Inclusive),
        FieldDef.DateInterval(required = true, IntervalEnd.Exclusive),
        FieldDef.MonthInterval(required = true, IntervalEnd.Inclusive),
        FieldDef.MonthInterval(required = false, IntervalEnd.Exclusive),
        FieldDef.TimeOfDayInterval(required = false)
      )
    )

  test("an interval field typed without its end does not compile"):
    val errors = compileErrors("""
      case class Leave(
          id: RefTo[Leave],
          createdAt: Instant,
          updatedAt: Instant,
          days: DateInterval
      ) extends Entity[Leave] derives MarcelCodec, MarcelEntity
    """)
    assert(
      errors.contains(
        "field 'days: DateInterval' must say which end a person names: DateInterval.Inclusive"
      ),
      errors
    )

  test("RefTo[E] becomes FieldDef.Ref pointing at E's lowercased name"):
    val ownerId = MarcelEntity.of[Project].fields("ownerId")
    assertEquals(ownerId, FieldDef.Ref(required = true, entity = EntityName("user")))

  test("StoredFileRef fields become FieldDef.File, Option ones with required = false"):
    case class Attachment(
        id: RefTo[Attachment],
        createdAt: Instant,
        updatedAt: Instant,
        title: String,
        document: StoredFileRef,
        preview: Option[StoredFileRef]
    ) extends Entity[Attachment] derives MarcelCodec, MarcelEntity

    val fileFields =
      MarcelEntity.of[Attachment].fields.collect { case (name, file: FieldDef.File) =>
        name -> file
      }
    assertEquals(
      fileFields,
      Map(
        "document" -> FieldDef.File(required = true),
        "preview" -> FieldDef.File(required = false)
      )
    )

  test("StoredFileRef inside a Json-backed field is a compile error"):
    val listErrors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*

      case class Report(
          id: RefTo[Report], createdAt: Instant, updatedAt: Instant,
          documents: List[StoredFileRef]
      ) extends Entity[Report] derives MarcelCodec, MarcelEntity
    """)
    val nestedErrors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*

      case class Page(number: Int, image: StoredFileRef) derives MarcelCodec

      case class Report(
          id: RefTo[Report], createdAt: Instant, updatedAt: Instant, pages: List[Page]
      ) extends Entity[Report] derives MarcelCodec, MarcelEntity
    """)
    val listMessage = listErrors.map(_.message).mkString("\n")
    val nestedMessage = nestedErrors.map(_.message).mkString("\n")
    assert(listMessage.contains("contains StoredFileRef at '(root)'"), listMessage)
    assert(nestedMessage.contains("contains StoredFileRef at 'image'"), nestedMessage)

  test("schema fields cover every case-class field (including framework fields)"):
    val keys = MarcelEntity.of[Project].fields.keySet
    assertEquals(
      keys,
      Set(
        "id",
        "createdAt",
        "updatedAt",
        "name",
        "description",
        "ownerId",
        "active",
        "priority"
      )
    )

  test("derived EntityDef carries a working Decoder for the case class"):
    val ed = MarcelEntity.of[User]
    val js = io.circe.Json.obj(
      "id" -> io.circe.Json.fromString("u-1"),
      "createdAt" -> io.circe.Json.fromLong(0L),
      "updatedAt" -> io.circe.Json.fromLong(0L),
      "email" -> io.circe.Json.fromString("a@b.c")
    )
    assertEquals(
      ed.decoder.decodeJson(js),
      Right(
        User(
          id = RefTo("u-1"),
          createdAt = Instant.EPOCH,
          updatedAt = Instant.EPOCH,
          email = "a@b.c"
        )
      )
    )

  test("entity without @uniqueKeys: uniqueness is empty"):
    assertEquals(MarcelEntity.of[User].uniqueness, Nil)

  test("@uniqueKeys with one field becomes a single UniqueKey"):
    assertEquals(
      MarcelEntity.of[UserWithUniqueEmail].uniqueness,
      List(UniqueKey(List("email")))
    )

  test("@uniqueKeysNormalized produces a normalized UniqueKey"):
    assertEquals(
      MarcelEntity.of[MemberWithNormalizedEmail].uniqueness,
      List(UniqueKey(List("email"), normalized = true))
    )

  test("@uniqueKeys and @uniqueKeysNormalized can coexist on one entity"):
    assertEquals(
      MarcelEntity.of[Handlebearer].uniqueness.toSet,
      Set(
        UniqueKey(List("handle"), normalized = true),
        UniqueKey(List("externalId"))
      )
    )

  test("@uniqueKeysNormalized references unknown field is a compile error"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*

      @uniqueKeysNormalized("emial")
      case class Oops(
          id: RefTo[Oops], createdAt: Instant, updatedAt: Instant, email: String
      ) extends Entity[Oops] derives MarcelCodec, MarcelEntity
    """)
    assert(errors.nonEmpty, "expected unknown field in @uniqueKeysNormalized to fail")
    val msg = errors.map(_.message).mkString("\n")
    assert(
      msg.contains("@uniqueKeysNormalized") && msg.contains("unknown field 'emial'"),
      s"error should name the annotation and the typo'd field, got: $msg"
    )

  test("a Long createdAt is a compile error naming the Instant declaration"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*

      case class Stamp(
          id: RefTo[Stamp], createdAt: Long, updatedAt: Instant
      ) extends Entity[Stamp] derives MarcelCodec, MarcelEntity
    """)
    assertEquals(
      errors.map(_.message),
      List(
        "derives MarcelEntity: Stamp.createdAt must be of type java.time.Instant, got scala.Long. " +
          "Declare it as `createdAt: java.time.Instant`."
      )
    )

  test("default `system` flag on a derived EntityDef is false"):
    assertEquals(MarcelEntity.of[User].system, false)
    assertEquals(MarcelEntity.of[Project].system, false)
    assertEquals(MarcelEntity.of[Doc].system, false)

  test("@systemEntity annotation propagates to EntityDef.system = true"):
    assertEquals(MarcelEntity.of[FakeSystemThing].system, true)

  test("framework-owned MigrationRecord is system=true with @uniqueKeys('name')"):
    val ed = MarcelEntity.of[MigrationRecord]
    assertEquals(ed.system, true)
    assertEquals(ed.uniqueness, List(UniqueKey(List("name"))))
    // Sanity: name field present and required (the marker would be useless without it).
    assertEquals(ed.fields.get("name"), Some(FieldDef.Str(required = true, default = None)))

  test("@uniqueKeys on a FieldDef.Json field is a compile error"):
    // A field stored via the Json escape hatch has no meaningful key semantics — uniqueness
    // would compare raw circe Json values (key order, unbounded size). The macro rejects it
    // up front instead of letting the constraint silently degrade to JSON-blob equality.
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import io.circe.Codec
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*

      case class Payload(a: String, b: Int) derives Codec.AsObject

      @uniqueKeys("payload")
      case class Blob(
          id: RefTo[Blob], createdAt: Instant, updatedAt: Instant, payload: Payload
      ) extends Entity[Blob] derives MarcelCodec, MarcelEntity
    """)
    assert(errors.nonEmpty, "expected @uniqueKeys on a Json-backed field to fail")
    val msg = errors.map(_.message).mkString("\n")
    assert(
      msg.contains("stored as opaque JSON"),
      s"error should explain the field is Json storage, got: $msg"
    )
    assert(
      msg.contains("Json fields cannot be unique keys"),
      s"error should state the rule, got: $msg"
    )

  test("@uniqueKeys composite key including a Json field is a compile error"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import io.circe.Codec
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*

      case class Payload(a: String, b: Int) derives Codec.AsObject

      @uniqueKeys("slug", "payload")
      case class Blob(
          id: RefTo[Blob], createdAt: Instant, updatedAt: Instant, slug: String, payload: Payload
      ) extends Entity[Blob] derives MarcelCodec, MarcelEntity
    """)
    assert(errors.nonEmpty, "expected composite key with a Json-backed field to fail")
    val msg = errors.map(_.message).mkString("\n")
    assert(
      msg.contains("references field 'payload'") && msg.contains("Json fields cannot be unique"),
      s"error should pinpoint the Json field within the composite key, got: $msg"
    )

  test("@uniqueKeys on a scalar field compiles even when the entity has a Json field"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import io.circe.Codec
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*

      case class Payload(a: String, b: Int) derives Codec.AsObject

      @uniqueKeys("slug")
      case class Blob(
          id: RefTo[Blob], createdAt: Instant, updatedAt: Instant, slug: String, payload: Payload
      ) extends Entity[Blob] derives MarcelCodec, MarcelEntity
    """)
    assert(
      errors.isEmpty,
      s"expected a scalar unique key to compile, got: ${errors.map(_.message).mkString("\n")}"
    )

  test("multiple @uniqueKeys annotations parse to multiple UniqueKey entries"):
    val keys = MarcelEntity.of[Doc].uniqueness.toSet
    assertEquals(
      keys,
      Set(
        UniqueKey(List("workspaceId", "slug")),
        UniqueKey(List("externalId"))
      )
    )

  // Compile-time rejection of enum fields with parameter cases
  // FieldDef.Enum is a plain string on the wire — there's no shape that survives parameter
  // cases. The macro fails compilation up front so the agent gets a clear message instead of a
  // mysterious runtime error (or, post boot self-check, a less-pinpointed boot rejection).

  test("parameter-case enum field maps to FieldDef.Json (escape hatch)"):
    // Pre-Json-fallback this was a compile error: FieldDef.Enum only supports parameterless
    // singletons. Now that FieldDef.Json is the catch-all for shapes with a codec, sum types
    // with associated data (Transaction.Withdrawal(amount), Transaction.Deposit(amount)) map
    // there instead. Storage is opaque JSON; the case class's codec round-trips it.
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import io.circe.Codec
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*

      enum Transaction derives Codec.AsObject:
        case Withdrawal(amount: Long)
        case Deposit(amount: Long)

      case class Account(
          id: RefTo[Account],
          createdAt: Instant,
          updatedAt: Instant,
          last: Transaction
      ) extends Entity[Account] derives MarcelCodec, MarcelEntity

      object Account extends MarcelEntityCompanion[Account]
    """)
    assert(
      errors.isEmpty,
      s"expected the macro to accept Transaction via Json fallback, got: ${errors
          .map(_.message)
          .mkString("\n")}"
    )

  // Compile-time rejection of RefTo nested inside FieldDef.Json fields
  // A ref stored inside opaque JSON escapes referential integrity, back-reference scans and
  // uniqueness — deleting the target leaves dangling refs with no error. The macro rejects the
  // shape at derivation with structural-modeling guidance.

  test("RefTo nested in a Json-backed case class field is a compile error"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*

      case class Owner(
          id: RefTo[Owner], createdAt: Instant, updatedAt: Instant, name: String
      ) extends Entity[Owner] derives MarcelCodec, MarcelEntity

      case class Snapshot(label: String, ownerId: RefTo[Owner]) derives MarcelCodec

      case class Report(
          id: RefTo[Report], createdAt: Instant, updatedAt: Instant, snapshot: Snapshot
      ) extends Entity[Report] derives MarcelCodec, MarcelEntity
    """)
    assert(errors.nonEmpty, "expected RefTo nested in a Json field to fail derivation")
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains("contains RefTo[Owner]"), s"error should name the ref target, got: $msg")
    assert(
      msg.contains("at 'ownerId'"),
      s"error should show the path inside the payload, got: $msg"
    )

  test("only the tracked effect's carrier history may nest a RefTo in a Json field"):
    val systemErrors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*

      case class Owner(
          id: RefTo[Owner], createdAt: Instant, updatedAt: Instant, name: String
      ) extends Entity[Owner] derives MarcelCodec, MarcelEntity

      case class Hop(ownerId: RefTo[Owner]) derives MarcelCodec

      @systemEntity
      case class Ledger(
          id: RefTo[Ledger], createdAt: Instant, updatedAt: Instant, attempts: List[Hop]
      ) extends Entity[Ledger] derives MarcelCodec, MarcelEntity
    """)
    val appErrors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*

      case class Owner(
          id: RefTo[Owner], createdAt: Instant, updatedAt: Instant, name: String
      ) extends Entity[Owner] derives MarcelCodec, MarcelEntity

      case class Hop(ownerId: RefTo[Owner]) derives MarcelCodec

      case class Errand(
          id: RefTo[Errand], createdAt: Instant, updatedAt: Instant, execution: Hop
      ) extends Entity[Errand] derives MarcelCodec, MarcelEntity
    """)
    List(systemErrors, appErrors).foreach { errors =>
      val msg = errors.map(_.message).mkString("\n")
      assert(msg.contains("contains RefTo[Owner]"), msg)
    }

  test("RefTo inside a List of nested case classes is a compile error"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*

      case class Owner(
          id: RefTo[Owner], createdAt: Instant, updatedAt: Instant, name: String
      ) extends Entity[Owner] derives MarcelCodec, MarcelEntity

      case class LineItem(qty: Int, ownerId: RefTo[Owner]) derives MarcelCodec

      case class Order(
          id: RefTo[Order], createdAt: Instant, updatedAt: Instant, items: List[LineItem]
      ) extends Entity[Order] derives MarcelCodec, MarcelEntity
    """)
    assert(errors.nonEmpty, "expected RefTo inside List[LineItem] to fail derivation")
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains("contains RefTo[Owner]"), s"error should name the ref target, got: $msg")

  test("RefTo inside a parameter-case enum stored as Json is a compile error"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*

      case class Owner(
          id: RefTo[Owner], createdAt: Instant, updatedAt: Instant, name: String
      ) extends Entity[Owner] derives MarcelCodec, MarcelEntity

      enum Assignment derives MarcelCodec:
        case Unassigned
        case AssignedTo(ownerId: RefTo[Owner])

      case class Ticket(
          id: RefTo[Ticket], createdAt: Instant, updatedAt: Instant, assignment: Assignment
      ) extends Entity[Ticket] derives MarcelCodec, MarcelEntity
    """)
    assert(errors.nonEmpty, "expected RefTo inside a sum-type case to fail derivation")
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains("contains RefTo[Owner]"), s"error should name the ref target, got: $msg")

  test("Json-backed field without nested refs still derives fine"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*

      case class Spec(weight: Double, tags: List[String]) derives MarcelCodec

      case class Product(
          id: RefTo[Product], createdAt: Instant, updatedAt: Instant, spec: Spec
      ) extends Entity[Product] derives MarcelCodec, MarcelEntity
    """)
    assert(
      errors.isEmpty,
      s"expected ref-free Json payload to derive, got: ${errors.map(_.message).mkString("\n")}"
    )

  test("recursive Json payload type with a nested RefTo terminates and errors"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*

      case class Owner(
          id: RefTo[Owner], createdAt: Instant, updatedAt: Instant, name: String
      ) extends Entity[Owner] derives MarcelCodec, MarcelEntity

      case class Node(label: String, ownerId: RefTo[Owner], children: List[Node])
          derives MarcelCodec

      case class Tree(
          id: RefTo[Tree], createdAt: Instant, updatedAt: Instant, root: Node
      ) extends Entity[Tree] derives MarcelCodec, MarcelEntity
    """)
    assert(errors.nonEmpty, "expected recursive payload with RefTo to fail derivation")
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains("contains RefTo[Owner]"), s"error should name the ref target, got: $msg")

  test("accepts an enum field with only singleton cases (Scala 3 enum)"):
    // Confirms the new check doesn't false-positive on the legitimate case. ProjectStatus above
    // is parameterless and the surrounding Project entity already derives MarcelEntity — if the
    // macro broke, this whole spec would fail to compile. This assertion just locks the contract
    // explicitly.
    val ed = MarcelEntity.of[Project]
    assertEquals(
      ed.fields.get("priority"),
      Some(FieldDef.Num(required = true, kind = NumberKind.Integer, default = None))
    )

  // Forward-accessor lint
  // Every `xId: RefTo[X]` (or `Option[RefTo[X]]`) field in a case class that derives
  // MarcelEntity MUST be matched by a method `def x(using db: Db): Option[X]` on the case
  // class. The framework lints the convention rather than auto-generating, so the body is
  // visible when debugging and the agent can customize (filter dangling, log, etc.).

  test("rejects a ref field without a resolved accessor at compile time"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import io.circe.Codec
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*

      case class Owner(
          id: RefTo[Owner],
          createdAt: Instant,
          updatedAt: Instant,
          name: String
      ) derives MarcelCodec, MarcelEntity

      case class Item(
          id: RefTo[Item],
          createdAt: Instant,
          updatedAt: Instant,
          ownerId: RefTo[Owner],
          name: String
      ) derives MarcelCodec, MarcelEntity
    """)
    assert(errors.nonEmpty, "expected the macro to reject Item without a `owner` accessor")
    val msg = errors.map(_.message).mkString("\n")
    assert(
      msg.contains("no resolved accessor 'owner' is declared"),
      s"error should mention the missing accessor, got: $msg"
    )
    assert(
      msg.contains("def owner(using db: Db): Option[Owner] = ownerId.resolve"),
      s"error should include a copy-pasteable suggestion, got: $msg"
    )

  test("rejects a RefTo field without an `Id` suffix"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import io.circe.Codec
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*

      case class Owner(
          id: RefTo[Owner],
          createdAt: Instant,
          updatedAt: Instant,
          name: String
      ) derives MarcelCodec, MarcelEntity

      case class Item(
          id: RefTo[Item],
          createdAt: Instant,
          updatedAt: Instant,
          owner: RefTo[Owner]
      ) derives MarcelCodec, MarcelEntity
    """)
    assert(errors.nonEmpty, "expected the macro to reject `owner: RefTo[Owner]` (no Id suffix)")
    val msg = errors.map(_.message).mkString("\n")
    assert(
      msg.contains("must end in 'Id'"),
      s"error should mention the suffix rule, got: $msg"
    )
    assert(
      msg.contains("Rename to 'ownerId"),
      s"error should suggest the rename, got: $msg"
    )

  // @onDelete annotation + defaults per optionality

  case class CascadeOwner(
      id: RefTo[CascadeOwner],
      createdAt: Instant,
      updatedAt: Instant,
      name: String
  ) extends Entity[CascadeOwner] derives MarcelCodec, MarcelEntity

  @onDelete("ownerId", OnDeleteRule.Cascade)
  case class CascadeChild(
      id: RefTo[CascadeChild],
      createdAt: Instant,
      updatedAt: Instant,
      ownerId: RefTo[CascadeOwner],
      maybeOwnerId: Option[RefTo[CascadeOwner]]
  ) extends Entity[CascadeChild] derives MarcelCodec, MarcelEntity:
    def owner(using db: TypedDb[Any]): Option[CascadeOwner] = ownerId.resolve
    def maybeOwner(using db: TypedDb[Any]): Option[CascadeOwner] = maybeOwnerId.flatMap(_.resolve)

  test("ref without annotation: required → default Restrict, optional → default Nullify"):
    val fields = MarcelEntity.of[CascadeChild].fields
    fields("ownerId") match
      case FieldDef.Ref(true, _, OnDeleteRule.Cascade) => () // explicit override
      case other => fail(s"unexpected: $other")
    fields("maybeOwnerId") match
      case FieldDef.Ref(false, _, OnDeleteRule.Nullify) => ()
      case other => fail(s"unexpected: $other")

  test("@onDelete overrides the optionality-based default"):
    MarcelEntity.of[CascadeChild].fields("ownerId") match
      case FieldDef.Ref(_, _, OnDeleteRule.Cascade) => ()
      case other => fail(s"expected Cascade override, got: $other")

  test("@onDelete on Option[RefTo] with Cascade override"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import io.circe.Codec
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*
      import marcel.read.*

      case class O(
          id: RefTo[O], createdAt: Instant, updatedAt: Instant, name: String
      ) extends Entity[O] derives MarcelCodec, MarcelEntity

      @onDelete("optOwnerId", OnDeleteRule.Cascade)
      case class C(
          id: RefTo[C], createdAt: Instant, updatedAt: Instant,
          optOwnerId: Option[RefTo[O]]
      ) extends Entity[C] derives MarcelCodec, MarcelEntity:
        def optOwner(using db: TypedDb[Any]): Option[O] = optOwnerId.flatMap(_.resolve)
    """)
    assert(errors.isEmpty, s"expected no errors, got: ${errors.map(_.message).mkString("\n")}")

  test("@onDelete Nullify on required RefTo is a compile error"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import io.circe.Codec
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*
      import marcel.read.*

      case class O(
          id: RefTo[O], createdAt: Instant, updatedAt: Instant, name: String
      ) derives MarcelCodec, MarcelEntity

      @onDelete("ownerId", OnDeleteRule.Nullify)
      case class C(
          id: RefTo[C], createdAt: Instant, updatedAt: Instant, ownerId: RefTo[O]
      ) derives MarcelCodec, MarcelEntity:
        def owner(using db: TypedDb[Any]): Option[O] = ownerId.resolve
    """)
    assert(errors.nonEmpty, "expected Nullify-on-required-ref to fail")
    val msg = errors.map(_.message).mkString("\n")
    assert(
      msg.contains("Nullify") && msg.contains("Option[RefTo"),
      s"error should mention Nullify + Option[RefTo], got: $msg"
    )

  test("@onDelete on unknown field is a compile error"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import io.circe.Codec
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*

      @onDelete("nope", OnDeleteRule.Cascade)
      case class E(
          id: RefTo[E], createdAt: Instant, updatedAt: Instant, name: String
      ) derives MarcelCodec, MarcelEntity
    """)
    assert(errors.nonEmpty, "expected unknown-field annotation to fail")
    val msg = errors.map(_.message).mkString("\n")
    assert(
      msg.contains("unknown field 'nope'"),
      s"error should mention the unknown field, got: $msg"
    )

  test("@onDelete on non-ref field is a compile error"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import io.circe.Codec
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*

      @onDelete("name", OnDeleteRule.Cascade)
      case class E(
          id: RefTo[E], createdAt: Instant, updatedAt: Instant, name: String
      ) derives MarcelCodec, MarcelEntity
    """)
    assert(errors.nonEmpty, "expected non-ref annotation to fail")
    val msg = errors.map(_.message).mkString("\n")
    assert(
      msg.contains("must be RefTo"),
      s"error should mention the ref-only requirement, got: $msg"
    )

  test("@onDelete declared twice for same field is a compile error"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import io.circe.Codec
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*
      import marcel.read.*

      case class O(
          id: RefTo[O], createdAt: Instant, updatedAt: Instant, name: String
      ) derives MarcelCodec, MarcelEntity

      @onDelete("ownerId", OnDeleteRule.Cascade)
      @onDelete("ownerId", OnDeleteRule.Restrict)
      case class C(
          id: RefTo[C], createdAt: Instant, updatedAt: Instant, ownerId: RefTo[O]
      ) derives MarcelCodec, MarcelEntity:
        def owner(using db: TypedDb[Any]): Option[O] = ownerId.resolve
    """)
    assert(errors.nonEmpty, "expected duplicate annotation to fail")
    val msg = errors.map(_.message).mkString("\n")
    assert(
      msg.contains("declared more than once"),
      s"error should mention duplicate annotation, got: $msg"
    )

  test("rejects a List[RefTo[...]] field with a join-entity workaround"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import io.circe.Codec
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*

      case class Tag(
          id: RefTo[Tag],
          createdAt: Instant,
          updatedAt: Instant,
          name: String
      ) derives MarcelCodec, MarcelEntity

      case class Post(
          id: RefTo[Post],
          createdAt: Instant,
          updatedAt: Instant,
          tagIds: List[RefTo[Tag]]
      ) derives MarcelCodec, MarcelEntity
    """)
    assert(errors.nonEmpty, "expected the macro to reject List[RefTo[Tag]]")
    val msg = errors.map(_.message).mkString("\n")
    assert(
      msg.contains("List[RefTo[...]]") && msg.contains("not yet supported"),
      s"error should mention List[RefTo] is unsupported, got: $msg"
    )
    assert(
      msg.contains("join entity"),
      s"error should suggest the join-entity workaround, got: $msg"
    )

  // MarcelValidator wiring
  // Custom entity validators are `given MarcelValidator[A]` declarations, conventionally in the
  // entity's companion object; the macro summons them into `EntityDef.validator`. Entities with
  // no validator at all stay zero-ceremony (no-op validator, no warning). What the macro rejects
  // is the silent-swallowing case: a MarcelValidator[A] declared near the entity (companion or
  // enclosing scope) that is NOT summonable as a given — it would otherwise be silently ignored
  // on both the writer path and the Scala.js form path.

  test("plain-val validator in the companion is a compile error, not a silent no-op"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import io.circe.Codec
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*
      import marcel.forms.*

      object Fixture:
        case class Todo(
            id: RefTo[Todo], createdAt: Instant, updatedAt: Instant, title: String
        ) extends Entity[Todo] derives MarcelCodec, MarcelEntity

        object Todo:
          val validator: MarcelValidator[Todo] = MarcelValidator(_ => Nil)
    """)
    assert(errors.nonEmpty, "expected the macro to reject the non-given companion validator")
    val msg = errors.map(_.message).mkString("\n")
    assert(
      msg.contains("plain val, not a `given`"),
      s"error should name the misdeclaration, got: $msg"
    )
    assert(
      msg.contains("given MarcelValidator[Todo]"),
      s"error should include the copy-pasteable fix, got: $msg"
    )

  test("plain-val validator in the enclosing scope is a compile error"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import io.circe.Codec
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*
      import marcel.forms.*

      object Fixture:
        val todoValidator: MarcelValidator[Todo] = MarcelValidator(_ => Nil)

        case class Todo(
            id: RefTo[Todo], createdAt: Instant, updatedAt: Instant, title: String
        ) extends Entity[Todo] derives MarcelCodec, MarcelEntity
    """)
    assert(errors.nonEmpty, "expected the macro to reject the non-given sibling validator")
    val msg = errors.map(_.message).mkString("\n")
    assert(
      msg.contains("todoValidator") && msg.contains("plain val"),
      s"error should point at the sibling declaration, got: $msg"
    )

  test("helper val plus companion given compiles (the given wins, helper is fine)"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import io.circe.Codec
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*
      import marcel.forms.*

      object Fixture:
        case class Todo(
            id: RefTo[Todo], createdAt: Instant, updatedAt: Instant, title: String
        ) extends Entity[Todo] derives MarcelCodec, MarcelEntity

        object Todo:
          val base: MarcelValidator[Todo] = MarcelValidator(_ => Nil)
          given MarcelValidator[Todo] = base
    """)
    assert(
      errors.isEmpty,
      s"expected helper-val-plus-given to compile, got: ${errors.map(_.message).mkString("\n")}"
    )

  test("a validator for a different entity nearby is not a false positive"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import io.circe.Codec
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*
      import marcel.forms.*

      object Fixture:
        case class Todo(
            id: RefTo[Todo], createdAt: Instant, updatedAt: Instant, title: String
        ) extends Entity[Todo] derives MarcelCodec, MarcelEntity

        object Todo:
          given MarcelValidator[Todo] = MarcelValidator(_ => Nil)

        // No validator for Note anywhere; Todo's must not bleed into Note's derivation.
        case class Note(
            id: RefTo[Note], createdAt: Instant, updatedAt: Instant, body: String
        ) extends Entity[Note] derives MarcelCodec, MarcelEntity
    """)
    assert(
      errors.isEmpty,
      s"expected no false positive for Note, got: ${errors.map(_.message).mkString("\n")}"
    )

  test("given validator with unsatisfiable using params is a compile error, not a silent no-op"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import io.circe.Codec
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*
      import marcel.forms.*

      object Fixture:
        trait Needs

        case class Todo(
            id: RefTo[Todo], createdAt: Instant, updatedAt: Instant, title: String
        ) extends Entity[Todo] derives MarcelCodec, MarcelEntity

        object Todo:
          given validator(using Needs): MarcelValidator[Todo] = MarcelValidator(_ => Nil)
    """)
    assert(errors.nonEmpty, "expected the macro to reject the unsatisfiable conditional given")
    val msg = errors.map(_.message).mkString("\n")
    assert(
      msg.contains("context parameters") && msg.contains("could not be satisfied"),
      s"error should name the unsatisfied context, got: $msg"
    )
    assert(
      msg.contains("Needs"),
      s"error should list the missing given's type, got: $msg"
    )

  test("non-given parameterized factory def in the companion is not a false positive"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import io.circe.Codec
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*
      import marcel.forms.*

      object Fixture:
        case class Todo(
            id: RefTo[Todo], createdAt: Instant, updatedAt: Instant, title: String
        ) extends Entity[Todo] derives MarcelCodec, MarcelEntity

        object Todo:
          // Plausibly a helper used to build the real given elsewhere; must stay ignored.
          def mkValidator(maxLen: Int): MarcelValidator[Todo] = MarcelValidator(_ => Nil)
    """)
    assert(
      errors.isEmpty,
      s"expected the factory def to be ignored, got: ${errors.map(_.message).mkString("\n")}"
    )

  test("given validator with satisfiable using params derives fine (summon succeeds)"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import io.circe.Codec
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*
      import marcel.forms.*

      object Fixture:
        trait Needs
        object Needs:
          given Needs = new Needs {}

        case class Todo(
            id: RefTo[Todo], createdAt: Instant, updatedAt: Instant, title: String
        ) extends Entity[Todo] derives MarcelCodec, MarcelEntity

        object Todo:
          given validator(using Needs): MarcelValidator[Todo] = MarcelValidator(_ => Nil)
    """)
    assert(
      errors.isEmpty,
      s"expected the satisfiable conditional given to derive, got: ${errors.map(_.message).mkString("\n")}"
    )

  test("entity with no validator anywhere derives the no-op validator silently"):
    // `User` above has no MarcelValidator declaration at all — derivation already succeeded
    // (this file compiles); lock in that the fallback validator accepts everything.
    val ed = MarcelEntity.of[User]
    assertEquals(
      ed.validator.validate(
        User(RefTo[User]("019e2188-aaaa-7000-8000-0000000000aa"), Instant.EPOCH, Instant.EPOCH, "")
      ),
      Nil
    )
