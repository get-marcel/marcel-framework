package marcel.test

import java.time.Instant

import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.policy.{EntityPolicyRegistry, EntityRecordPolicy}
import marcel.read.*
import munit.FunSuite

/** Covers `Schema.entitiesOf[S]`: derives the framework's `List[EntityDef[?]]` from a named-tuple
  * schema. Replaces the manual `List(MarcelEntity.of[A], MarcelEntity.of[B], ...)` boilerplate apps
  * wrote for `RuntimeOptions.entities`.
  */
class SchemaEntitiesSpec extends FunSuite:

  case class Item(
      id: RefTo[Item],
      createdAt: Instant,
      updatedAt: Instant,
      name: String
  ) extends Entity[Item] derives MarcelCodec, MarcelEntity

  case class Account(
      id: RefTo[Account],
      createdAt: Instant,
      updatedAt: Instant,
      email: String
  ) extends Entity[Account] derives MarcelCodec, MarcelEntity

  type SingleSchema = Tuple1[(items: Item)]
  type Schema = (items: Item, accounts: Account)

  test("entitiesOf returns one EntityDef per schema element, in declaration order"):
    val es = Schema.entitiesOf[Schema]
    assertEquals(es.length, 2)
    assertEquals(es.map(_.name), List(EntityName("item"), EntityName("account")))

  test("entitiesOf returns the same EntityDef instance as MarcelEntity.of[X]"):
    val es = Schema.entitiesOf[Schema]
    assertEquals(es(0).fields, MarcelEntity.of[Item].fields)
    assertEquals(es(1).fields, MarcelEntity.of[Account].fields)

  // Back-ref accessor lint
  // When an entity S has a `RefTo[T]` field, T must declare a back-ref accessor named after S's
  // schema label (e.g. Schema(`projects: Project`, …) → `def projects(using db: Db): List[Project]`
  // on the targeted entity). Multiple fields from the same S to T = ambiguous, requires explicit
  // accessors with caller-chosen names.

  test("rejects a schema where the targeted entity is missing the back-ref accessor"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import io.circe.Codec
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*
      import marcel.read.*

      case class User(
          id: RefTo[User],
          createdAt: Instant,
          updatedAt: Instant,
          name: String
      ) derives MarcelCodec, MarcelEntity

      case class Project(
          id: RefTo[Project],
          createdAt: Instant,
          updatedAt: Instant,
          ownerId: RefTo[User],
          name: String
      ) derives MarcelCodec, MarcelEntity:
        def owner(using db: TypedDb[Any]): Option[User] = ownerId.resolve

      type ProjSchema = (projects: Project, users: User)
      val xs = Schema.entitiesOf[ProjSchema]
    """)
    assert(errors.nonEmpty, "expected the macro to reject User without a `projects` accessor")
    val msg = errors.map(_.message).mkString("\n")
    assert(
      msg.contains("no back-ref accessor 'projects'"),
      s"error should mention the missing back-ref accessor, got: $msg"
    )
    assert(
      msg.contains("def projects(using db: Db): List[Project]"),
      s"error should include a copy-pasteable suggestion, got: $msg"
    )

  test("rejects ambiguous back-refs and lists every offending field"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import io.circe.Codec
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*
      import marcel.read.*

      case class User(
          id: RefTo[User],
          createdAt: Instant,
          updatedAt: Instant,
          name: String
      ) derives MarcelCodec, MarcelEntity

      case class Project(
          id: RefTo[Project],
          createdAt: Instant,
          updatedAt: Instant,
          adminId: RefTo[User],
          memberId: RefTo[User]
      ) derives MarcelCodec, MarcelEntity:
        def admin(using db: TypedDb[Any]): Option[User] = adminId.resolve
        def member(using db: TypedDb[Any]): Option[User] = memberId.resolve

      type ProjSchema = (projects: Project, users: User)
      val xs = Schema.entitiesOf[ProjSchema]
    """)
    assert(errors.nonEmpty, "expected ambiguity error for Project's two refs to User")
    val msg = errors.map(_.message).mkString("\n")
    assert(
      msg.contains("multiple") && msg.contains("ambiguous"),
      s"error should describe the ambiguity, got: $msg"
    )
    assert(
      msg.contains("adminId") && msg.contains("memberId"),
      s"error should list both offending fields, got: $msg"
    )

  // Schema reachability lint
  // Every `RefTo[X]` (also Option[RefTo[X]] and List[RefTo[X]]) on a schema entity implies X
  // must be in the schema too. Today, omitting X surfaces as `UNKNOWN_ENTITY` at the first
  // command emitting the ref — far from cause. Surfacing at `Schema.entitiesOf[S]` puts the
  // error on the actual omission with an actionable schema-shape suggestion.

  test("rejects a schema where a RefTo target is not declared"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import io.circe.Codec
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*
      import marcel.read.*

      case class User(
          id: RefTo[User],
          createdAt: Instant,
          updatedAt: Instant,
          name: String
      ) derives MarcelCodec, MarcelEntity

      case class Project(
          id: RefTo[Project],
          createdAt: Instant,
          updatedAt: Instant,
          ownerId: RefTo[User],
          name: String
      ) derives MarcelCodec, MarcelEntity:
        def owner(using db: TypedDb[Any]): Option[User] = ownerId.resolve

      // Single-entity schema must use case class shape (Scala 3 named tuples need ≥ 2 elements).
      case class ProjSchema(projects: Project)
      val xs = Schema.entitiesOf[ProjSchema]
    """)
    assert(errors.nonEmpty, "expected the macro to reject schema missing User")
    val msg = errors.map(_.message).mkString("\n")
    assert(
      msg.contains("User is not declared in the Schema"),
      s"error should name the missing target, got: $msg"
    )
    assert(
      msg.contains("Project") && msg.contains("ownerId"),
      s"error should locate the offending field, got: $msg"
    )
    assert(
      msg.contains("users: User"),
      s"error should include a schema-shape suggestion, got: $msg"
    )

  test("rejects a schema where an Option[RefTo[X]] target is not declared"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import io.circe.Codec
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*
      import marcel.read.*

      case class Address(
          id: RefTo[Address],
          createdAt: Instant,
          updatedAt: Instant,
          street: String
      ) derives MarcelCodec, MarcelEntity

      case class Order(
          id: RefTo[Order],
          createdAt: Instant,
          updatedAt: Instant,
          shippingAddressId: Option[RefTo[Address]]
      ) derives MarcelCodec, MarcelEntity:
        def shippingAddress(using db: TypedDb[Any]): Option[Address] = shippingAddressId.resolve

      case class OrdSchema(orders: Order)
      val xs = Schema.entitiesOf[OrdSchema]
    """)
    assert(errors.nonEmpty, "expected the macro to reject schema missing Address (Option ref)")
    val msg = errors.map(_.message).mkString("\n")
    assert(
      msg.contains("Address is not declared in the Schema"),
      s"error should detect Option[RefTo[X]] target, got: $msg"
    )

  test("accepts a schema where every RefTo target is declared"):
    // Positive path: covered by the existing two-entity Schema at the top of this spec
    // (Item + Account, no cross-refs) — but this one exercises the reachability code with a
    // RefTo present, to make sure the new pass doesn't false-positive on valid schemas.
    case class RUser(
        id: RefTo[RUser],
        createdAt: Instant,
        updatedAt: Instant,
        name: String
    ) extends Entity[RUser] derives MarcelCodec, MarcelEntity:
      def rprojects(using db: TypedDb[Any]): List[RProject] =
        db.view[RProject].where(_.ownerId == this.id)

    case class RProject(
        id: RefTo[RProject],
        createdAt: Instant,
        updatedAt: Instant,
        ownerId: RefTo[RUser],
        name: String
    ) extends Entity[RProject] derives MarcelCodec, MarcelEntity:
      def owner(using db: TypedDb[Any]): Option[RUser] = ownerId.resolve

    type ReachableSchema = (rprojects: RProject, rusers: RUser)
    val es = Schema.entitiesOf[ReachableSchema]
    assertEquals(es.length, 2)

  test("accepts a schema where every back-ref accessor is declared"):
    // Positive path: this Schema compiles cleanly because User declares `def projects` AND Project
    // declares `def owner`. If the back-ref lint regressed (false positive), this test would fail
    // to compile.
    case class WUser(
        id: RefTo[WUser],
        createdAt: Instant,
        updatedAt: Instant,
        name: String
    ) extends Entity[WUser] derives MarcelCodec, MarcelEntity:
      // Accessor name = schema label for WProject = "wprojects"
      def wprojects(using db: TypedDb[Any]): List[WProject] =
        db.view[WProject].where(_.ownerId == this.id)

    case class WProject(
        id: RefTo[WProject],
        createdAt: Instant,
        updatedAt: Instant,
        ownerId: RefTo[WUser],
        name: String
    ) extends Entity[WProject] derives MarcelCodec, MarcelEntity:
      def owner(using db: TypedDb[Any]): Option[WUser] = ownerId.resolve

    type WiredSchema = (wprojects: WProject, wusers: WUser)
    val es = Schema.entitiesOf[WiredSchema]
    assertEquals(es.length, 2)

  // System-entity ref targets (User)
  // `@systemEntity` targets (User, …) are resolved by the runtime without being declared in the
  // app Schema. Reachability must skip them, and the back-ref accessor lint never fires for them
  // (they're never in the schema pairs). This makes `ownerId: RefTo[User]` + `@ownedBy` — the
  // canonical ownership link the docs recommend — compile as written, instead of the macro wall
  // that pushed template agents to raw String ids / denormalized emails / dropped ownership.

  test(
    "accepts a schema whose entity references the system User via @ownedBy without declaring User"
  ):
    @ownedBy("ownerId")
    case class OTask(
        id: RefTo[OTask],
        createdAt: Instant,
        updatedAt: Instant,
        title: String,
        ownerId: RefTo[User] // required RefTo[User]; the system entity is not in the Schema
    ) extends Entity[OTask] derives MarcelCodec, MarcelEntity:
      def owner(using db: TypedDb[Any]): Option[User] = ownerId.resolve

    // Single-entity schema uses the case-class shape (named tuples need ≥ 2 elements).
    case class OSchema(otasks: OTask)
    val es = Schema.entitiesOf[OSchema]
    assertEquals(es.length, 1)
    assertEquals(es.map(_.name), List(EntityName("oTask"))) // lowercaseFirst of OTask

  test("rejects @onDelete Cascade pointing at a system entity (User)"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import io.circe.Codec
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*
      import marcel.read.*

      @onDelete("ownerId", OnDeleteRule.Cascade)
      case class CTask(
          id: RefTo[CTask],
          createdAt: Instant,
          updatedAt: Instant,
          ownerId: RefTo[User]
      ) derives MarcelCodec, MarcelEntity:
        def owner(using db: TypedDb[Any]): Option[User] = ownerId.resolve
    """)
    assert(errors.nonEmpty, "expected Cascade → system-entity to be rejected")
    val msg = errors.map(_.message).mkString("\n")
    assert(
      msg.contains("systemEntity") && msg.contains("Cascade"),
      s"error should flag Cascade onto a system entity, got: $msg"
    )

  // Ambiguous back-refs: declaring the explicit accessors clears the lint
  // Regression guard for the escape hatch: the 2+-refs branch used to `errorAndAbort`
  // unconditionally — the suggested accessors, once declared, never satisfied it. Now the lint
  // matches the derived names (`<field-sans-Id><S>s`) and clears when all are present.

  test("accepts two RefTo to the same target when both explicit back-ref accessors are declared"):
    case class BTeam(
        id: RefTo[BTeam],
        createdAt: Instant,
        updatedAt: Instant,
        name: String
    ) extends Entity[BTeam] derives MarcelCodec, MarcelEntity:
      // Derived accessor names for BMatch's two refs = `<field-sans-Id>BMatchs`.
      def homeTeamBMatchs(using db: TypedDb[Any]): List[BMatch] =
        db.view[BMatch].where(_.homeTeamId == this.id)
      def awayTeamBMatchs(using db: TypedDb[Any]): List[BMatch] =
        db.view[BMatch].where(_.awayTeamId == this.id)

    case class BMatch(
        id: RefTo[BMatch],
        createdAt: Instant,
        updatedAt: Instant,
        homeTeamId: RefTo[BTeam],
        awayTeamId: RefTo[BTeam]
    ) extends Entity[BMatch] derives MarcelCodec, MarcelEntity:
      def homeTeam(using db: TypedDb[Any]): Option[BTeam] = homeTeamId.resolve
      def awayTeam(using db: TypedDb[Any]): Option[BTeam] = awayTeamId.resolve

    type BSchema = (bteams: BTeam, bmatches: BMatch)
    val es = Schema.entitiesOf[BSchema]
    assertEquals(es.length, 2)

  test("ambiguous back-refs: with one of two accessors declared, only the missing one is reported"):
    // The escape hatch reports only STILL-missing accessors — declaring one must not keep the lint
    // firing about it. Accessor names derive from the SOURCE entity (Restriction): `giverId` →
    // `giverRestrictions`. Here `giverRestrictions` is declared, `receiverRestrictions` is not.
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import io.circe.Codec
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*
      import marcel.read.*

      case class Participation(
          id: RefTo[Participation],
          createdAt: Instant,
          updatedAt: Instant,
          name: String
      ) derives MarcelCodec, MarcelEntity:
        def giverRestrictions(using db: TypedDb[Any]): List[Restriction] =
          db.view[Restriction].where(_.giverId == this.id)

      case class Restriction(
          id: RefTo[Restriction],
          createdAt: Instant,
          updatedAt: Instant,
          giverId: RefTo[Participation],
          receiverId: RefTo[Participation]
      ) derives MarcelCodec, MarcelEntity:
        def giver(using db: TypedDb[Any]): Option[Participation] = giverId.resolve
        def receiver(using db: TypedDb[Any]): Option[Participation] = receiverId.resolve

      type RSchema = (participations: Participation, restrictions: Restriction)
      val xs = Schema.entitiesOf[RSchema]
    """)
    assert(errors.nonEmpty, "expected the still-missing accessor to keep the lint firing")
    val msg = errors.map(_.message).mkString("\n")
    assert(
      msg.contains("receiverId") && msg.contains("receiverRestrictions"),
      s"error should name the missing accessor's field, got: $msg"
    )
    assert(
      !msg.contains("giverId"),
      s"the already-declared accessor's field must NOT be listed, got: $msg"
    )

  test("a registry that does not match the schema fails when the list is read, not built"):
    val registryNamingAGhost = EntityPolicyRegistry.of(
      EntityRecordPolicy.currentState(EntityName("item")),
      EntityRecordPolicy.currentState(EntityName("account")),
      EntityRecordPolicy.currentState(EntityName("ghost"))
    )
    val witness = SchemaEntities.derived[Schema](using registryNamingAGhost)
    val firstRead = intercept[IllegalArgumentException](witness.list)
    val laterRead = intercept[IllegalArgumentException](witness.list)
    assert(firstRead.getMessage.contains("record policies for unknown entities: ghost"))
    assertEquals(laterRead.getMessage, firstRead.getMessage)
