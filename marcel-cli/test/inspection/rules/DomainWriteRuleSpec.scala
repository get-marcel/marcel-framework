package marcel.cli.inspection.rules

import marcel.cli.report.*
import marcel.cli.workspace.*
import munit.FunSuite

import java.nio.file.Files

class DomainWriteRuleSpec extends FunSuite:
  test("erases nested comments and quoted writes without moving live code") {
    val source =
      "val before = 1 /* outer\n" +
        "  /* Booking.create(args) */ hidden */ val sample = \"EventDraft.createEntity(x)\"\n" +
        "val live = Booking.create(args)\n"

    val erased = DomainWriteRule.eraseCommentsAndStrings(source)

    assertEquals(erased.length, source.length)
    assertEquals(erased.zip(source).collect { case ('\n', '\n') => '\n' }.length, 3)
    assert(!erased.contains("EventDraft.createEntity"), erased)
    assertEquals(erased.indexOf("val live"), source.indexOf("val live"))
    assert(erased.contains("Booking.create(args)"), erased)
  }

  test("warns for direct drafts outside an existing service layer") {
    val root = WorkspaceLayout(Files.createTempDirectory("marcel-domain-write-rule"))
    Files.createDirectories(root.resolve("jvm/services"))
    Files.writeString(
      root.resolve("jvm/services/BookingService.scala"),
      "object BookingService\n"
    )
    Files.writeString(
      root.resolve("jvm/Handlers.scala"),
      "object Handlers:\n  val draft = Booking.create(args)\n"
    )

    val issues = DomainWriteRule.inspect(root)
    assertEquals(issues.map(_.code), List(DomainWriteRule.Code))
    assertEquals(issues.head.severity, Severity.Warning)
    assertEquals(issues.head.source, Some(SourceLocation("jvm/Handlers.scala", 2)))
  }

  test("ignores service-owned drafts and examples in comments or strings") {
    val root = WorkspaceLayout(Files.createTempDirectory("marcel-domain-write-rule-clean"))
    Files.createDirectories(root.resolve("jvm/services"))
    Files.writeString(
      root.resolve("jvm/services/BookingService.scala"),
      "object BookingService:\n  val draft = Booking.create(args)\n"
    )
    Files.writeString(
      root.resolve("jvm/Handlers.scala"),
      "// Booking.create(args)\n" +
        "val example = \"booking.update(...)\"\n" +
        "val result = BookingService.create(args)\n"
    )

    assertEquals(DomainWriteRule.inspect(root), Nil)
  }

  test("public source inspection keeps escaped quotes and character literals out of live code") {
    val root = WorkspaceLayout(Files.createTempDirectory("marcel-domain-write-rule-quotes"))
    Files.createDirectories(root.resolve("jvm/services"))
    Files.writeString(root.resolve("jvm/services/BookingService.scala"), "object BookingService\n")
    Files.writeString(
      root.resolve("jvm/Handlers.scala"),
      "val example = \"ignore \\\"Booking.create(args)\\\" here\"\n" +
        "val slash = '/'\n" +
        "val quote = '\\''\n" +
        "/* EventDraft.deleteEntity[Booking](id) */\n" +
        "val live = Booking.update(args)\n"
    )

    assertEquals(
      DomainWriteRule.inspect(root).map(_.source),
      List(Some(SourceLocation("jvm/Handlers.scala", 5)))
    )
  }

  test("does not impose service architecture when an app has no service yet") {
    val root = WorkspaceLayout(Files.createTempDirectory("marcel-domain-write-rule-service-free"))
    Files.createDirectories(root.resolve("jvm"))
    Files.writeString(root.resolve("jvm/Handlers.scala"), "val draft = Item.create(args)\n")
    assertEquals(DomainWriteRule.inspect(root), Nil)
  }

  test("ignores migration backfills and unrelated delete methods") {
    val root = WorkspaceLayout(Files.createTempDirectory("marcel-domain-write-rule-exceptions"))
    Files.createDirectories(root.resolve("jvm/services"))
    Files.createDirectories(root.resolve("jvm/migrations"))
    Files.writeString(root.resolve("jvm/services/BookingService.scala"), "object BookingService\n")
    Files.writeString(
      root.resolve("jvm/migrations/SeedBookingsMigration.scala"),
      "object SeedBookingsMigration extends Migration[Any](date, slug):\n" +
        "  def run(using Db, Clock, Random) = List(Booking.create(args))\n"
    )
    Files.writeString(
      root.resolve("jvm/Handlers.scala"),
      "java.nio.file.Files.delete(path)\nclient.delete(request)\n"
    )

    assertEquals(DomainWriteRule.inspect(root), Nil)
  }

  test("warns for explicit EventDraft entity deletion outside services") {
    val root = WorkspaceLayout(Files.createTempDirectory("marcel-domain-write-rule-delete"))
    Files.createDirectories(root.resolve("jvm/services"))
    Files.writeString(root.resolve("jvm/services/BookingService.scala"), "object BookingService\n")
    Files.writeString(
      root.resolve("jvm/Handlers.scala"),
      "val draft = EventDraft.deleteEntity[Booking](booking.id)\n"
    )

    assertEquals(DomainWriteRule.inspect(root).map(_.code), List(DomainWriteRule.Code))
  }

  test("ignores mutable collection updates and catches low-level EventDraft creates") {
    val root = WorkspaceLayout(Files.createTempDirectory("marcel-domain-write-rule-low-level"))
    Files.createDirectories(root.resolve("jvm/services"))
    Files.writeString(root.resolve("jvm/services/BookingService.scala"), "object BookingService\n")
    Files.writeString(
      root.resolve("jvm/Handlers.scala"),
      "cache.update(key, value)\n" +
        "val draft = EventDraft.createEntity[Booking](NewBooking())\n"
    )

    val issues = DomainWriteRule.inspect(root)
    assertEquals(issues.map(_.source), List(Some(SourceLocation("jvm/Handlers.scala", 2))))
  }
