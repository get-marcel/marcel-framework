package marcel.cli.inspection.readers

import marcel.cli.compile.*
import marcel.cli.inspection.*
import marcel.cli.inspection.inventory.*
import marcel.cli.scaffold.FrameworkJars
import munit.FunSuite

import java.io.File
import scala.concurrent.duration.*

/** Classifies inline and plain read rules against the real framework. */
class ReadVisibilityFrameworkSuite extends FunSuite:
  override val munitTimeout: Duration = 5.minutes

  private def frameworkJars: List[String] =
    val frameworkJar = FrameworkJars.jvmJar.toString
    val dependencies = sys.env
      .get("MARCEL_FRAMEWORK_CLASSPATH")
      .map(_.trim)
      .filter(_.nonEmpty)
      .getOrElse(fail("MARCEL_FRAMEWORK_CLASSPATH unset: run via ./test.sh"))
      .split(File.pathSeparator)
      .toList
      .filter(_.endsWith(".jar"))
    frameworkJar :: dependencies

  private val entitiesSource =
    """package app

import java.time.Instant
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.policy.*
import marcel.read.*

case class Ticket(id: RefTo[Ticket], createdAt: Instant, updatedAt: Instant, ownerId: RefTo[User])
    extends Entity[Ticket] derives MarcelCodec, MarcelEntity:
  def owner(using db: Db): Option[User] = ownerId.resolve
object Ticket extends MarcelEntityCompanion[Ticket]

case class Memo(id: RefTo[Memo], createdAt: Instant, updatedAt: Instant, ownerId: RefTo[User])
    extends Entity[Memo] derives MarcelCodec, MarcelEntity:
  def owner(using db: Db): Option[User] = ownerId.resolve
object Memo extends MarcelEntityCompanion[Memo]

case class Board(id: RefTo[Board], createdAt: Instant, updatedAt: Instant)
    extends Entity[Board] derives MarcelCodec, MarcelEntity
object Board extends MarcelEntityCompanion[Board]

case class Notice(id: RefTo[Notice], createdAt: Instant, updatedAt: Instant)
    extends Entity[Notice] derives MarcelCodec, MarcelEntity
object Notice extends MarcelEntityCompanion[Notice]

case class Secret(id: RefTo[Secret], createdAt: Instant, updatedAt: Instant)
    extends Entity[Secret] derives MarcelCodec, MarcelEntity
object Secret extends MarcelEntityCompanion[Secret]

type Schema = (tickets: Ticket, memos: Memo, boards: Board, notices: Notice, secrets: Secret)

type Db = TypedDb[Schema]

case class AuthContext(actor: Option[User]) derives MarcelCodec

object Visibility:
  val entries = List(
    ReadRuleEntry.of[Schema, AuthContext, Ticket](
      ReadRule.sameUser[Schema, AuthContext, Ticket](_.ownerId)
    ),
    ReadRuleEntry.of[Schema, AuthContext, Memo](
      ReadPredicate.sameUser[Schema, AuthContext, Memo](_.ownerId)
    ),
    ReadRuleEntry.of[Schema, AuthContext, Board](ReadPredicate.authenticated),
    ReadRuleEntry.of[Schema, AuthContext, Notice](ReadPredicate.always),
    ReadRuleEntry.of[Schema, AuthContext, Secret](ReadPredicate.never)
  )
"""

  test("inline sameUser rules and predicates classify as Owner against the real framework") {
    val jars = frameworkJars.map(jar => s"\"$jar\"").mkString(" ")
    val actual = AppWorkspace.inspect(
      "marcel-read-visibility-framework",
      Platform.Jvm,
      List(s"//> using jars $jars")
    )("shared/Entities.scala" -> entitiesSource)
    assertEquals(
      actual.entities.map(entity => entity.ref -> entity.visibility).toMap,
      Map(
        "Ticket" -> ActualVisibility.Owner,
        "Memo" -> ActualVisibility.Owner,
        "Board" -> ActualVisibility.Authenticated,
        "Notice" -> ActualVisibility.Public,
        "Secret" -> ActualVisibility.Hidden
      )
    )
  }
