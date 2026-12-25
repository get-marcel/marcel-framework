package marcel.cli.inspection.rules

import marcel.cli.inspection.*
import marcel.cli.report.*
import munit.FunSuite

/** Test symbol-resolved domain writes with compiled TASTy fixtures. */
class DomainWriteRuleTastySpec extends FunSuite:

  private val appSource =
    """package app

import java.time.Instant
import marcel.core.*
import marcel.entity.*

case class Booking(id: String, createdAt: Instant, updatedAt: Instant, status: String)
    extends Entity[Booking]

given bookingDef: EntityDef[Booking] = EntityDef("booking")

object Booking extends MarcelEntityCompanion[Booking]

case class NewBooking(status: String)
case class BookingStatus(status: String)
"""

  private val sharedWriteSource =
    """package app

import marcel.core.*

object SharedDrafts:
  def draft(args: NewBooking): EventDraft = Booking.create(args)
"""

  private val serviceSource =
    """package app

import marcel.core.*

object BookingService:
  def open(args: NewBooking): EventDraft = Booking.create(args)
  def create(args: NewBooking): EventDraft = Booking.create(args)
"""

  private val migrationSource =
    """package app

import marcel.core.*
import marcel.evolution.*

object SeedBookings extends Migration[Unit]:
  def run(): List[EventDraft] = List(Booking.create(NewBooking("open")))
"""

  private val handlerSource =
    """package app

import marcel.core.*
import marcel.entity.*

object Handlers:
  // Booking.create(NewBooking("open")) — a write spelled in a comment is not in TASTy at all.
  val spelled = "Booking.create(NewBooking(open))"
  val delegated = BookingService.create(NewBooking("open"))
  val created = Booking.create(NewBooking("open"))
  val validated = Booking.createValidated(NewBooking("open"))
  val lowLevel = EventDraft.createEntity[Booking](NewBooking("open"))
  val patched = EventDraft.updateEntity(Patch[BookingStatus]("booking"))
  val removed = EventDraft.deleteEntity[Booking]("ref")
  def rename(booking: Booking): EventDraft = booking.update(_.copy(status = "renamed"))
  def drop(booking: Booking): EventDraft = booking.delete
  val cache = scala.collection.mutable.Map.empty[String, String]
  def cached(): Unit = cache.update("key", "value")
"""

  private def lineOf(declaration: String): Int =
    val index = handlerSource.indexOf(declaration)
    assert(index >= 0, s"'$declaration' not found in the fixture")
    handlerSource.take(index).count(_ == '\n') + 1

  private def sources: Seq[(String, String)] =
    Seq(
      "shared/marcelWrites.scala" -> AppWorkspace.entityWriteStub,
      "shared/entityExt.scala" -> AppWorkspace.entityExtStub,
      "shared/App.scala" -> appSource,
      "shared/SharedDrafts.scala" -> sharedWriteSource,
      "jvm/services/BookingService.scala" -> serviceSource,
      "jvm/SeedBookings.scala" -> migrationSource,
      "jvm/Handlers.scala" -> handlerSource
    )

  private lazy val results: (List[Diagnostic], List[Diagnostic]) =
    AppWorkspace.inspectedJvm("marcel-domain-write-surface")(sources*) { (root, inspected) =>
      (AppWorkspace.ran(inspected.domainWrites), DomainWriteRule.inspect(root))
    }

  private def treeIssues: List[Diagnostic] = results._1
  private def textIssues: List[Diagnostic] = results._2

  test("every framework write outside jvm/services is flagged, by symbol") {
    assertEquals(
      treeIssues.flatMap(_.source),
      List(
        SourceLocation("jvm/Handlers.scala", lineOf("val created")),
        SourceLocation("jvm/Handlers.scala", lineOf("val validated")),
        SourceLocation("jvm/Handlers.scala", lineOf("val lowLevel")),
        SourceLocation("jvm/Handlers.scala", lineOf("val patched")),
        SourceLocation("jvm/Handlers.scala", lineOf("val removed")),
        SourceLocation("jvm/Handlers.scala", lineOf("def rename")),
        SourceLocation("jvm/Handlers.scala", lineOf("def drop"))
      )
    )
    assertEquals(treeIssues.map(_.code).distinct, List(DomainWriteRule.Code))
    assertEquals(treeIssues.map(_.severity).distinct, List(Severity.Warning))
    assert(treeIssues.head.hint.exists(_.contains("<Root>Service")), treeIssues.head.hint)
  }

  test("service-owned, service-delegated, migration, shared and comment writes stay clean") {
    val flagged = treeIssues.flatMap(_.source).map(_.file).distinct
    assertEquals(flagged, List("jvm/Handlers.scala"))
    val lines = treeIssues.flatMap(_.source).map(_.line).toSet
    assert(!lines(lineOf("val delegated")), "a service call must not be a framework write")
    assert(!lines(lineOf("val spelled")), "a string literal must not be a write")
    assert(!lines(lineOf("def cached")), "a collection update must not be a write")
  }

  test("the textual validate path sees the subset its regex can express") {
    assertEquals(
      textIssues.flatMap(_.source),
      List(
        SourceLocation("jvm/Handlers.scala", lineOf("val created")),
        SourceLocation("jvm/Handlers.scala", lineOf("val lowLevel")),
        SourceLocation("jvm/Handlers.scala", lineOf("val patched")),
        SourceLocation("jvm/Handlers.scala", lineOf("val removed"))
      )
    )
    val shared = SourceLocation("jvm/Handlers.scala", lineOf("val created"))
    assertEquals(
      treeIssues.find(_.source.contains(shared)),
      textIssues.find(_.source.contains(shared))
    )
  }

  test("no service layer means no architecture to impose, on either path") {
    val serviceFreeHandler =
      """package app

object Handlers:
  val created = Booking.create(NewBooking("open"))
"""
    AppWorkspace.inspectedJvm("marcel-domain-write-service-free")(
      "shared/marcelWrites.scala" -> AppWorkspace.entityWriteStub,
      "shared/entityExt.scala" -> AppWorkspace.entityExtStub,
      "shared/App.scala" -> appSource,
      "jvm/Handlers.scala" -> serviceFreeHandler
    ) { (root, inspected) =>
      assertEquals(inspected.domainWrites, Right(Nil))
      assertEquals(DomainWriteRule.inspect(root), Nil)
    }
  }
