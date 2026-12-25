package marcel.test

import java.time.Instant

import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.policy.*
import munit.FunSuite

/** Covers `ReadRules.exhaustive`: app read policies must explicitly name every app entity. */
class ReadPolicyExhaustiveSpec extends FunSuite:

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
  type AuthContext = Unit

  test("accepts exactly one rule per schema entity"):
    val rules =
      ReadRules.exhaustive[Schema, AuthContext](
        ReadRuleEntry.of[Schema, AuthContext, Project](ReadRule.public),
        ReadRuleEntry.of[Schema, AuthContext, Task](ReadRule.hidden)
      )

    assertEquals(rules.entries.map(_.entityName), List(EntityName("project"), EntityName("task")))

  test("rejects missing schema entities"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import io.circe.Codec
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*
      import marcel.policy.*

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
      type AuthContext = Unit

      val rules =
        ReadRules.exhaustive[Schema, AuthContext](
          ReadRuleEntry.of[Schema, AuthContext, Project](ReadRule.public)
        )
    """)
    val msg = errors.map(_.message).mkString("\n")
    assert(errors.nonEmpty, "expected exhaustive read policy to reject a missing entity")
    assert(
      msg.contains("must name every app entity exactly once") && msg.contains("missing: Task"),
      s"error should name the missing entity, got: $msg"
    )

  test("rejects duplicate schema entities"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import io.circe.Codec
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*
      import marcel.policy.*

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
      type AuthContext = Unit

      val rules =
        ReadRules.exhaustive[Schema, AuthContext](
          ReadRuleEntry.of[Schema, AuthContext, Project](ReadRule.public),
          ReadRuleEntry.of[Schema, AuthContext, Project](ReadRule.hidden),
          ReadRuleEntry.of[Schema, AuthContext, Task](ReadRule.hidden)
        )
    """)
    val msg = errors.map(_.message).mkString("\n")
    assert(errors.nonEmpty, "expected exhaustive read policy to reject duplicate entities")
    assert(
      msg.contains("must name every app entity exactly once") && msg.contains("duplicate: Project"),
      s"error should name the duplicate entity, got: $msg"
    )

  test("rejects entries that are not in the schema"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import io.circe.Codec
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*
      import marcel.policy.*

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

      case class AuditLog(
          id: RefTo[AuditLog],
          createdAt: Instant,
          updatedAt: Instant,
          message: String
      ) extends Entity[AuditLog] derives MarcelCodec, MarcelEntity

      type Schema = (projects: Project, tasks: Task)
      type AuthContext = Unit

      val rules =
        ReadRules.exhaustive[Schema, AuthContext](
          ReadRuleEntry.of[Schema, AuthContext, Project](ReadRule.public),
          ReadRuleEntry.of[Schema, AuthContext, Task](ReadRule.hidden),
          ReadRuleEntry.of[Schema, AuthContext, AuditLog](ReadRule.hidden)
        )
    """)
    val msg = errors.map(_.message).mkString("\n")
    assert(errors.nonEmpty, "expected exhaustive read policy to reject extra entities")
    assert(
      msg.contains("must name every app entity exactly once") && msg.contains(
        "not in schema: AuditLog"
      ),
      s"error should name the extra entity, got: $msg"
    )
