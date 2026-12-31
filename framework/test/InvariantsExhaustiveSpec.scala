package marcel.test

import java.time.Instant

import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.i18n.Message
import marcel.read.*
import marcel.rules.*
import munit.FunSuite

/** Covers `Invariants.exhaustive`: every schema entity must appear at least once (multiple entries
  * per entity are allowed — two limits on the same entity are natural; `Invariant.none[E]` is the
  * explicit opt-out and must be the entity's only entry).
  */
class InvariantsExhaustiveSpec extends FunSuite:

  case class Project(
      id: RefTo[Project],
      createdAt: Instant,
      updatedAt: Instant,
      name: String
  ) extends Entity[Project] derives MarcelCodec, MarcelEntity

  case class Task(
      id: RefTo[Task],
      createdAt: Instant,
      updatedAt: Instant,
      projectId: RefTo[Project],
      title: String
  ) extends Entity[Task] derives MarcelCodec, MarcelEntity:
    def project(using db: TypedDb[Any]): Option[Project] = projectId.resolve

  type Schema = (projects: Project, tasks: Task)

  test("accepts full coverage, including multiple entries per entity"):
    val set = Invariants.exhaustive[Schema](
      Invariant.none[Project],
      Invariant.count[Task](_.projectId).atMost(100),
      Invariant.count[Task](_.projectId).atLeast(0),
      Invariant
        .count[Task](_.projectId)
        .atMost(100)
        .message(violation => Message(app.Copy.atMost, "max" -> violation.limit))
    )
    assertEquals(set.entries.size, 4)

  test("names the object that declares the set, unless a caller or an instance has a say in it"):
    def definer(set: InvariantSet) = set.definition.map(_.in)
    val named = Some(InvariantsExhaustiveSpec.getClass)
    assertEquals(definer(InvariantsExhaustiveSpec.set), named)
    assertEquals(definer(InvariantsExhaustiveSpec.computed), named)
    assertEquals(definer(InvariantsExhaustiveSpec.limitedTo(3)), None)
    assertEquals(definer(DeclaredInInstance().set), None)
    assertEquals(definer(PassedToParent.set), None)

  test("tells apart the sets of one object, or names none when their text may not show it"):
    import InvariantsExhaustiveSpec.*
    val sets = set :: computed :: inOneList
    assertEquals(sets.flatMap(_.definition).distinct.size, 4)
    assertEquals((fromLocal :: throughInline).map(_.definition), List(None, None, None))

  test("accepts an empty schema with no entries"):
    case class Empty()
    val set = Invariants.exhaustive[Empty]()
    assert(set.isEmpty)

  test("rejects a missing schema entity"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*
      import marcel.rules.*

      case class Project(
          id: RefTo[Project],
          createdAt: Instant,
          updatedAt: Instant,
          name: String
      ) extends Entity[Project] derives MarcelCodec, MarcelEntity

      case class Task(
          id: RefTo[Task],
          createdAt: Instant,
          updatedAt: Instant,
          title: String
      ) extends Entity[Task] derives MarcelCodec, MarcelEntity

      type Schema = (projects: Project, tasks: Task)

      val set = Invariants.exhaustive[Schema](
        Invariant.none[Project]
      )
    """)
    val msg = errors.map(_.message).mkString("\n")
    assert(errors.nonEmpty, "expected exhaustive invariants to reject a missing entity")
    assert(
      msg.contains("must cover every app entity") && msg.contains("missing: Task"),
      s"error should name the missing entity, got: $msg"
    )

  test("rejects entries not in the schema"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*
      import marcel.rules.*

      case class Project(
          id: RefTo[Project],
          createdAt: Instant,
          updatedAt: Instant,
          name: String
      ) extends Entity[Project] derives MarcelCodec, MarcelEntity

      case class Stray(
          id: RefTo[Stray],
          createdAt: Instant,
          updatedAt: Instant,
          name: String
      ) extends Entity[Stray] derives MarcelCodec, MarcelEntity

      type Schema = (projects: Project)

      val set = Invariants.exhaustive[Schema](
        Invariant.none[Project],
        Invariant.none[Stray]
      )
    """)
    val msg = errors.map(_.message).mkString("\n")
    assert(errors.nonEmpty, "expected exhaustive invariants to reject a non-schema entity")
    assert(msg.contains("not in schema: Stray"), s"error should name the stray entity, got: $msg")

private object InvariantsExhaustiveSpec:
  case class Empty()

  val set: InvariantSet = Invariants.exhaustive[Empty]()
  def computed: InvariantSet = Invariants.exhaustive[Empty]()
  def limitedTo(limit: Int): InvariantSet =
    if limit > 0 then Invariants.exhaustive[Empty]() else set

  final case class Item(id: RefTo[Item], createdAt: Instant, updatedAt: Instant, name: String)
      extends Entity[Item] derives MarcelCodec, MarcelEntity
  final case class Items(items: Item)

  val inOneList: List[InvariantSet] = List(
    Invariants.exhaustive[Items](Invariant.count[Item](_.name).atMost(1)),
    Invariants.exhaustive[Items](Invariant.count[Item](_.name.length).atMost(1))
  )

  val fromLocal: InvariantSet =
    val nameOf = (item: Item) => item.name
    Invariants.exhaustive[Items](Invariant.count[Item](nameOf).atMost(1))

  private inline def groupedBy(nameOf: Item => String): InvariantSet =
    Invariants.exhaustive[Items](Invariant.count[Item](nameOf).atMost(1))

  val throughInline: List[InvariantSet] =
    List(groupedBy(item => item.name), groupedBy(item => item.name.reverse))

private final class DeclaredInInstance:
  val set: InvariantSet = Invariants.exhaustive[InvariantsExhaustiveSpec.Empty]()

private abstract class Holder(val set: InvariantSet)

private object PassedToParent
    extends Holder(Invariants.exhaustive[InvariantsExhaustiveSpec.Empty]())
