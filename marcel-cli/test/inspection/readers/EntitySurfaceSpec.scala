package marcel.cli.inspection.readers

import java.nio.charset.StandardCharsets
import java.nio.file.Files
import marcel.cli.contract.model.*
import marcel.cli.inspection.*
import marcel.cli.inspection.inventory.*
import marcel.cli.workspace.*
import munit.FunSuite

/** Covers entity metadata extracted from compiler trees. */
class EntitySurfaceSpec extends FunSuite:

  private val frameworkStub =
    """package marcel

package core {
import scala.annotation.StaticAnnotation

trait Entity[A]

final case class EntityDef[A](name: String)
}

package entity {
import scala.annotation.StaticAnnotation

final class uniqueKeys(fields: String*) extends StaticAnnotation
final class uniqueKeysNormalized(fields: String*) extends StaticAnnotation
final class ownedBy(field: String) extends StaticAnnotation
final class unbounded extends StaticAnnotation
}

package policy {
import scala.annotation.StaticAnnotation
import marcel.core.*

final class ReadRule[S, AuthContext, A](val rendered: String):
  def and(other: ReadRule[S, AuthContext, A]): ReadRule[S, AuthContext, A] =
    new ReadRule(s"$rendered AND ${other.rendered}")
  def or(other: ReadRule[S, AuthContext, A]): ReadRule[S, AuthContext, A] =
    new ReadRule(s"$rendered OR ${other.rendered}")

object ReadRule:
  def public[S, AuthContext, A]: ReadRule[S, AuthContext, A] = new ReadRule("public")
  def authenticated[S, AuthContext, A]: ReadRule[S, AuthContext, A] = new ReadRule("authenticated")
  def hidden[S, AuthContext, A]: ReadRule[S, AuthContext, A] = new ReadRule("hidden")
  inline def sameUser[S, AuthContext, A](inline userOf: A => String): ReadRule[S, AuthContext, A] =
    new ReadRule("sameUser")

final class ReadPredicate[S, AuthContext, A]

object ReadPredicate:
  def always[S, AuthContext, A]: ReadPredicate[S, AuthContext, A] = new ReadPredicate
  def never[S, AuthContext, A]: ReadPredicate[S, AuthContext, A] = new ReadPredicate
  def auth[S, AuthContext, A](label: String)(
      f: (A, AuthContext) => Boolean
  ): ReadPredicate[S, AuthContext, A] = new ReadPredicate

final case class ReadRuleEntry[S, AuthContext, A](entity: EntityDef[A], rendered: String)

object ReadRuleEntry:
  def of[S, AuthContext, A](rule: ReadRule[S, AuthContext, A])(using
      entity: EntityDef[A]
  ): ReadRuleEntry[S, AuthContext, A] = ReadRuleEntry(entity, rule.rendered)
  def of[S, AuthContext, A](predicate: ReadPredicate[S, AuthContext, A])(using
      entity: EntityDef[A]
  ): ReadRuleEntry[S, AuthContext, A] = ReadRuleEntry(entity, "predicate")
}
"""

// Enum and Schema declaration order must survive extraction.
  private val appSource =
    """package app

import java.time.Instant
import marcel.core.*
import marcel.entity.*

enum TicketStatus:
  case Triage, Open, Blocked, Done

enum Channel(val code: String):
  case Web extends Channel("web")
  case Email extends Channel("email")
  case Campaign(name: String) extends Channel("campaign")

@uniqueKeys("number")
@uniqueKeysNormalized("email", "tenantId")
@ownedBy("ownerId")
case class Ticket(
    id: String,
    createdAt: Instant,
    updatedAt: Instant,
    number: String,
    email: String,
    tenantId: String,
    ownerId: String,
    status: TicketStatus
) extends Entity[Ticket]

@unbounded
case class Message(id: String, createdAt: Instant, updatedAt: Instant, body: String)
    extends Entity[Message]

case class Note(id: String, createdAt: Instant, updatedAt: Instant, text: String) extends Entity[Note]

case class Board(id: String, createdAt: Instant, updatedAt: Instant, title: String) extends Entity[Board]

case class Audit(id: String, createdAt: Instant, updatedAt: Instant, action: String) extends Entity[Audit]

case class Digest(id: String, createdAt: Instant, updatedAt: Instant, summary: String)
    extends Entity[Digest]

// Named-argument spelling of the annotation: the name is spelling, the literal is the surface.
@ownedBy(field = "ownerId")
case class Feed(id: String, createdAt: Instant, updatedAt: Instant, ownerId: String) extends Entity[Feed]

case class Unlisted(id: String, createdAt: Instant, updatedAt: Instant, label: String)
    extends Entity[Unlisted]

type Schema = (
    tickets: Ticket,
    inbox: Message,
    notes: Note,
    boards: Board,
    audits: Audit,
    digests: Digest,
    feeds: Feed,
    unlisted: Unlisted
)
"""

  private val accessSource =
    """package app

import marcel.core.*
import marcel.policy.*

type AuthContext = String

given ticketDef: EntityDef[Ticket] = EntityDef("ticket")
given messageDef: EntityDef[Message] = EntityDef("message")
given noteDef: EntityDef[Note] = EntityDef("note")
given boardDef: EntityDef[Board] = EntityDef("board")
given auditDef: EntityDef[Audit] = EntityDef("audit")
given digestDef: EntityDef[Digest] = EntityDef("digest")
given feedDef: EntityDef[Feed] = EntityDef("feed")

val rules = List(
  ReadRuleEntry.of[Schema, AuthContext, Message](ReadRule.public),
  // Named-argument spelling of the rule: it must classify like the positional one.
  ReadRuleEntry.of[Schema, AuthContext, Board](rule = ReadRule.authenticated),
  ReadRuleEntry.of[Schema, AuthContext, Note](ReadRule.hidden),
  // No explicit type arguments: the inferred ones still name the entity.
  ReadRuleEntry.of(ReadRule.sameUser[Schema, AuthContext, Ticket](_.ownerId)),
  // A comment naming ReadRule.public and a string literal saying "ReadRule.public" must not
  // make this entry public: the classification comes from resolved symbols.
  ReadRuleEntry.of[Schema, AuthContext, Audit](
    ReadPredicate.auth[Schema, AuthContext, Audit]("ReadRule.public")((row, auth) => true)
  ),
  // Composed rules are classified by their ROOT: a combinator builds something other than the
  // preset nested inside it, so neither of these is public/owner.
  ReadRuleEntry.of[Schema, AuthContext, Digest](
    ReadRule.public[Schema, AuthContext, Digest].and(ReadRule.authenticated)
  ),
  ReadRuleEntry.of[Schema, AuthContext, Feed](
    ReadRule.sameUser[Schema, AuthContext, Feed](_.ownerId).or(ReadRule.authenticated)
  )
  // ReadRule.public
)
"""

  private lazy val actual: AppContractSnapshot =
    val root = WorkspaceLayout(Files.createTempDirectory("marcel-entity-surface"))
    def write(relative: String, value: String): Unit =
      val path = root.resolve(relative)
      Files.createDirectories(path.getParent)
      Files.writeString(path, value, StandardCharsets.UTF_8)
    write("project.scala", "//> using scala 3.9.0\n//> using jvm 25\n")
    write("shared/Marcel.scala", frameworkStub)
    write("shared/App.scala", appSource)
    write("shared/Access.scala", accessSource)
    AppWorkspace.inspectedJvmAt(root).contract

  test("entity metadata annotations are read off the class symbol") {
    val ticket = actual.entities.find(_.ref == "Ticket").getOrElse(fail("Ticket missing"))
    assertEquals(
      ticket.unique,
      List(
        ActualUnique(List("number"), normalized = false),
        ActualUnique(List("email", "tenantId"), normalized = true)
      )
    )
    assertEquals(ticket.ownership, Some("ownerId"))
    assertEquals(ticket.boundedness, Boundedness.Bounded)

    val message = actual.entities.find(_.ref == "Message").getOrElse(fail("Message missing"))
    assertEquals(message.boundedness, Boundedness.Unbounded)
    assertEquals(message.unique, Nil)
    assertEquals(message.ownership, None)

    val note = actual.entities.find(_.ref == "Note").getOrElse(fail("Note missing"))
    assertEquals(note.boundedness, Boundedness.Bounded)
    assertEquals(note.ownership, None)
  }

  test("Schema members come from the declared type, distinct and sorted") {
    assertEquals(
      actual.schemaEntities,
      List("Audit", "Board", "Digest", "Feed", "Message", "Note", "Ticket", "Unlisted")
    )
    assertEquals(
      actual.schemaLabels.map(member => member.entityRef -> member.label),
      List(
        "Audit" -> "audits",
        "Board" -> "boards",
        "Digest" -> "digests",
        "Feed" -> "feeds",
        "Message" -> "inbox",
        "Note" -> "notes",
        "Ticket" -> "tickets",
        "Unlisted" -> "unlisted"
      )
    )
  }

  test("enum values keep declaration order, including parameterized cases") {
    assertEquals(
      actual.enums.map(value => value.ref -> value.values).toMap,
      Map(
        "TicketStatus" -> List("Triage", "Open", "Blocked", "Done"),
        "Channel" -> List("Web", "Email", "Campaign")
      )
    )
  }

  test("visibility is classified by resolved read-rule symbols, not by text") {
    assertEquals(
      actual.entities.map(entity => entity.ref -> entity.visibility).toMap,
      Map(
        "Message" -> ActualVisibility.Public,
        "Board" -> ActualVisibility.Authenticated,
        "Note" -> ActualVisibility.Hidden,
        "Ticket" -> ActualVisibility.Owner,
// Comments and strings cannot supply declaration metadata.
        "Audit" -> ActualVisibility.Custom,
        "Digest" -> ActualVisibility.Custom,
        "Feed" -> ActualVisibility.Custom,
        "Unlisted" -> ActualVisibility.Uninspectable
      )
    )
  }

  test("named arguments are spelling: the rule and the annotation still read the same") {
    // `ReadRuleEntry.of(rule = ReadRule.authenticated)` and `@ownedBy(field = "ownerId")`.
    assertEquals(
      actual.entities.find(_.ref == "Board").map(_.visibility),
      Some(ActualVisibility.Authenticated)
    )
    assertEquals(actual.entities.find(_.ref == "Feed").flatMap(_.ownership), Some("ownerId"))
  }

  test("a composed rule is custom, never the preset nested inside it") {
    val composed = actual.entities.filter(entity => Set("Digest", "Feed")(entity.ref))
    assertEquals(
      composed.map(entity => entity.ref -> entity.visibility),
      List("Digest" -> ActualVisibility.Custom, "Feed" -> ActualVisibility.Custom),
      clues(actual.entities.map(entity => entity.ref -> entity.visibility))
    )
  }
