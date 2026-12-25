package marcel.cli.inspection.rules

import java.nio.charset.StandardCharsets
import java.nio.file.Files
import marcel.cli.inspection.*
import marcel.cli.report.*
import marcel.cli.workspace.*
import munit.FunSuite

class EffectBoundaryRuleSpec extends FunSuite:
  test("the effect boundary rule allows registry aliases and rejects bypasses") {
    val root = WorkspaceLayout(Files.createTempDirectory("marcel-effect-boundary"))
    def write(relative: String, value: String): Unit =
      val path = root.resolve(relative)
      Files.createDirectories(path.getParent)
      Files.writeString(path, value, StandardCharsets.UTF_8)

    write("project.scala", "//> using scala 3.9.0\n//> using jvm 25\n")
    write(
      "shared/Capabilities.scala",
      """package marcel.effects
final class ReadEffect
"""
    )
    write(
      "shared/Ports.scala",
      """package app
trait PaymentPort:
  def charge_!()(using marcel.effects.ReadEffect): Unit
final class AppEffects(val payments: PaymentPort)
object NoopPayments extends PaymentPort:
  def charge_!()(using marcel.effects.ReadEffect): Unit = ()
object GlobalPayments:
  val live: PaymentPort = NoopPayments
"""
    )
    write(
      "jvm/Marcel.scala",
      """package marcel

package handlers {
trait CommandHandler[S, Auth, Ports, A, P]:
  protected given marcel.effects.ReadEffect = new marcel.effects.ReadEffect
  def handle(ports: Ports): Unit
  def onFailure(): Unit = ()
trait ServerQueryHandler[S, Auth, Ports, A, P, R]
}

package webhooks {
trait WebhookHandler[S, Ports]:
  protected given marcel.effects.ReadEffect = new marcel.effects.ReadEffect
  def handle(ports: Ports): Unit
}
"""
    )
    write(
      "jvm/Handlers.scala",
      """package app
import java.net.URI
import java.nio.file.{Files, Path}
import java.time.Instant
import java.util.UUID
import marcel.handlers.CommandHandler
import scala.concurrent.{ExecutionContext, Future}
import scala.io.Source

abstract class AppHandler extends CommandHandler[Any, Any, AppEffects, Any, Any]

object GoodHandler extends AppHandler:
  private def throughHelper(port: PaymentPort): Unit = port.charge_!()
  def handle(ports: AppEffects): Unit =
    val enabled = true
    if !enabled then ()
    val payments = ports.payments
    payments.charge_!()
    throughHelper(ports.payments)
    val _ = Path.of("pure")
    val _ = URI.create("https://example.test")
    val _ = Instant.parse("2026-01-01T00:00:00Z")
    val _ = UUID.fromString("00000000-0000-0000-0000-000000000000")

object GlobalHandler extends AppHandler:
  private def throughHelper(ports: AppEffects): Unit = ports.payments.charge_!()
  def handle(ports: AppEffects): Unit =
    throughHelper(new AppEffects(GlobalPayments.live))

final class CapturedHandler(raw: PaymentPort) extends AppHandler:
  def handle(ports: AppEffects): Unit = raw.charge_!()

object MutableAliasHandler extends AppHandler:
  def handle(ports: AppEffects): Unit =
    var payments = ports.payments
    payments = GlobalPayments.live
    payments.charge_!()

object FutureHandler extends AppHandler:
  private def throughHelper(port: PaymentPort): Unit = port.charge_!()
  private given ExecutionContext = ExecutionContext.global
  def handle(ports: AppEffects): Unit =
    val _ = Future { throughHelper(ports.payments) }
    val ready = Future.successful(())
    ready.foreach(_ => ports.payments.charge_!())
    val send = () => ports.payments.charge_!()
    val _ = Future(send())
    ExecutionContext.global.execute(() => ports.payments.charge_!())
    val task: Runnable = () => ports.payments.charge_!()
    ExecutionContext.global.execute(task)
    ExecutionContext.global.execute(new Runnable:
      def run(): Unit = ports.payments.charge_!()
    )

object DirectIoHandler extends AppHandler:
  def handle(ports: AppEffects): Unit =
    val _ = Files.readString(Path.of("unsafe"))
    val _ = Source.fromFile("unsafe")
    val _ = sys.env.get("UNSAFE")

object CallbackHandler extends AppHandler:
  def handle(ports: AppEffects): Unit = ()
  override def onFailure(): Unit =
    val _ = System.currentTimeMillis()

object QueryHandler extends marcel.handlers.ServerQueryHandler[Any, Any, AppEffects, Any, Any, Any]:
  def run(): Unit =
    val _ = Files.readString(Path.of("query-contract-allows-external-reads"))

object WebhookBypass extends marcel.webhooks.WebhookHandler[Any, AppEffects]:
  def handle(ports: AppEffects): Unit = GlobalPayments.live.charge_!()

final class FilePaymentPort(path: Path) extends PaymentPort:
  def charge_!()(using marcel.effects.ReadEffect): Unit =
    val _ = Files.exists(path)
"""
    )

    val issues = AppWorkspace.ran(AppWorkspace.inspectedJvmAt(root).effectBoundary)
    assertEquals(
      issues.groupMapReduce(_.code)(_ => 1)(_ + _),
      Map[DiagnosticCode, Int](
        InspectionCode.EffectPortReceiverBypass -> 4,
        InspectionCode.EffectCallAsyncBoundary -> 6,
        InspectionCode.DirectIoInHandler -> 4
      ),
      clues(issues)
    )
    assert(!issues.exists(_.source.exists(_.line <= 13)), clues(issues))
    assert(issues.forall(_.source.exists(_.file == "jvm/Handlers.scala")))
  }

  test("a command handler rejects direct java.time now calls and allows AppTime.today") {
    AppWorkspace.inspectedJvm("marcel-handler-clock")(
      "shared/Marcel.scala" -> """package marcel

package handlers {
import java.time.{LocalDate, ZoneOffset}

trait CommandHandler[S, Auth, Ports, A, P]:
  def handle(ports: Ports): Unit
}

package core {
import java.time.{LocalDate, ZoneOffset}

object AppTime:
  def today(): LocalDate = LocalDate.now(ZoneOffset.UTC)
}
""",
      "jvm/ClockHandler.scala" -> """package app
import java.time.{Instant, LocalTime, MonthDay, OffsetTime, Year, YearMonth}
import marcel.core.AppTime, marcel.handlers.CommandHandler
object ClockHandler extends CommandHandler[Any, Any, Unit, Any, Any]:
  def handle(ports: Unit): Unit =
    val _ = Instant.now()
    val _ = LocalTime.now()
    val _ = YearMonth.now()
    val _ = Year.now()
    val _ = MonthDay.now()
    val _ = OffsetTime.now()
    val _ = AppTime.today()
"""
    ) { (_, inspection) =>
      val issues = AppWorkspace.ran(inspection.effectBoundary)
      assertEquals(
        issues.map(issue => (issue.code, issue.source.map(_.line))),
        (6 to 11).toList.map(line => (InspectionCode.DirectIoInHandler, Some(line))),
        clues(issues)
      )
    }
  }

  test("a command handler may not call an LlmClient; a port's Live class may") {
    AppWorkspace.inspectedJvm("marcel-handler-llm")(
      "shared/Marcel.scala" -> """package marcel

package handlers {
trait CommandHandler[S, Auth, Ports, A, P]:
  def handle(ports: Ports): Unit
}
""",
      "jvm/Llm.scala" -> """package marcel.llm
final class LlmClient:
  def generate(instructions: String, prompt: String): Either[String, String] = Right(prompt)
  def complete(instructions: String, prompt: String): Either[String, String] = Right(prompt)
  def embed(text: String): Either[String, List[Double]] = Right(Nil)
""",
      "jvm/Handlers.scala" -> """package app
import marcel.handlers.CommandHandler
import marcel.llm.LlmClient
class SummaryLive(llm: LlmClient):
  def summarize_!(text: String): Either[String, String] = llm.complete("Summarize.", text)
object LlmHandler extends CommandHandler[Any, Any, Unit, Any, Any]:
  def handle(ports: Unit): Unit =
    val llm = LlmClient()
    val _ = llm.generate("Summarize.", "text")
    val _ = llm.complete("Summarize.", "text")
    val _ = llm.embed("text")
"""
    ) { (_, inspection) =>
      val issues = AppWorkspace.ran(inspection.effectBoundary)
      assertEquals(
        issues.map(issue => (issue.code, issue.source.map(_.line))),
        List(
          (InspectionCode.DirectIoInHandler, Some(9)),
          (InspectionCode.DirectIoInHandler, Some(10)),
          (InspectionCode.DirectIoInHandler, Some(11))
        ),
        clues(issues)
      )
    }
  }

  test("clock and file reads report the path through recursive workspace helpers") {
    AppWorkspace.inspectedJvm("marcel-handler-helpers")(
      "shared/Marcel.scala" -> """package marcel

package core {
import java.time.LocalDate

object AppTime:
  def today(): LocalDate = LocalDate.now()
}

package handlers {
import java.time.LocalDate

abstract class LiveQueryHandler[S, Auth, A, P, R]:
  def run(args: A, proof: P): R
trait CommandHandler[S, Auth, Ports, A, P]:
  def handle(ports: Ports): Unit
trait ServerQueryHandler[S, Auth, Ports, A, P, R]
}
""",
      "shared/Calendar.scala" -> """package app
object Calendar:
  def today: Long = marcel.core.AppTime.today().toEpochDay
  def next(remaining: Int): Long =
    if remaining == 0 then today else Bookings.todays(remaining - 1)
""",
      "shared/Bookings.scala" -> """package app
object Bookings:
  def todays(remaining: Int): Long = Calendar.next(remaining)
  def unused(): Long = java.time.Instant.now().toEpochMilli
""",
      "jvm/Handlers.scala" -> """package app
import java.nio.file.{Files, Path}
import marcel.handlers.{CommandHandler, LiveQueryHandler, ServerQueryHandler}
object TodayCount extends LiveQueryHandler[Any, Any, Int, Unit, Long]:
  def run(args: Int, proof: Unit): Long = Bookings.todays(args)
object Command extends CommandHandler[Any, Any, Unit, Any, Any]:
  def handle(ports: Unit): Unit =
    def unused(): Long = java.time.Instant.now().toEpochMilli
    val _ = Calendar.today
    val _ = FilesRead.contents
object External extends ServerQueryHandler[Any, Any, Unit, Any, Any, String]:
  def run(): String = FilesRead.externalContents
object FilesRead:
  def contents: String = Files.readString(Path.of("command"))
  def externalContents: String = Files.readString(Path.of("external query"))
"""
    ) { (_, inspection) =>
      val issues = AppWorkspace.ran(inspection.effectBoundary)
      assertEquals(
        issues.map(issue => (issue.code, issue.source)),
        List(
          (InspectionCode.DirectIoInHandler, Some(SourceLocation("jvm/Handlers.scala", 14))),
          (InspectionCode.DirectIoInHandler, Some(SourceLocation("shared/Calendar.scala", 3)))
        ),
        clues(issues)
      )
      assert(
        issues.head.message.contains(
          "Command.handle → FilesRead.contents → java.nio.file.Files.readString"
        )
      )
      assert(
        issues(1).message.contains(
          "TodayCount.run → Bookings.todays → Calendar.next → Calendar.today → marcel.core.AppTime.today"
        )
      )
    }
  }

  test(
    "handler helpers follow proven implementations through final methods, exact receivers and super"
  ) {
    AppWorkspace.inspectedJvm("marcel-handler-dispatch")(
      "shared/Marcel.scala" -> """package marcel

package handlers {
abstract class LiveQueryHandler[S, Auth, A, P, R]:
  def run(args: A, proof: P): R
}
""",
      "shared/Clocks.scala" -> """package app
import java.time.Instant
trait ClockHelper:
  def now(): Long = Instant.now().toEpochMilli
  final def fixed(): Long = System.nanoTime()
  def singletonNow: Long = System.currentTimeMillis()
  def closedNow(): Long = System.nanoTime()
  def shadowedNow: Long = System.currentTimeMillis()
object PureClock extends ClockHelper:
  override def now(): Long = 42
object ParentClock extends ClockHelper:
  def parentNow(): Long = super.now()
object SingletonClock extends ClockHelper:
  override def shadowedNow: Long = 42
final class ClosedClock extends ClockHelper
""",
      "jvm/Read.scala" -> """package app
import marcel.handlers.LiveQueryHandler
object Read extends LiveQueryHandler[Any, Any, Unit, Unit, Long]:
  private val helper: ClockHelper = PureClock
  def run(args: Unit, proof: Unit): Long =
    helper.now() + helper.fixed() + ParentClock.parentNow() + SingletonClock.singletonNow +
      (new ClosedClock).closedNow() + SingletonClock.shadowedNow
abstract class VirtualRead extends LiveQueryHandler[Any, Any, Unit, Unit, Long]:
  def now: Long = System.currentTimeMillis()
  final def fixedNow: Long = System.nanoTime()
  def run(args: Unit, proof: Unit): Long = now + fixedNow
object PureVirtualRead extends VirtualRead:
  override def now: Long = 42
"""
    ) { (_, inspection) =>
      val issues = AppWorkspace.ran(inspection.effectBoundary)
      assertEquals(
        issues.map(issue => (issue.code, issue.source)),
        (SourceLocation("jvm/Read.scala", 10) :: List(4, 5, 6, 7).map(
          SourceLocation("shared/Clocks.scala", _)
        )).map(location => InspectionCode.DirectIoInHandler -> Some(location)),
        clues(issues)
      )
      assert(
        issues.exists(_.message.contains("Read.run → ParentClock.parentNow → ClockHelper.now")),
        clues(issues)
      )
      assert(issues.exists(_.message.contains("Read.run → ClockHelper.fixed")), clues(issues))
      assert(
        issues.exists(_.message.contains("Read.run → ClockHelper.singletonNow")),
        clues(issues)
      )
      assert(issues.exists(_.message.contains("Read.run → ClockHelper.closedNow")), clues(issues))
    }
  }

  test("a shared helper reports both the command and live query remedies") {
    AppWorkspace.inspectedJvm("marcel-handler-helper-remedies")(
      "shared/Marcel.scala" -> """package marcel

package handlers {
abstract class LiveQueryHandler[S, Auth, A, P, R]:
  def run(args: A, proof: P): R
trait CommandHandler[S, Auth, Ports, A, P]:
  def handle(ports: Ports): Unit
}
""",
      "shared/Clock.scala" -> """package app
object Clock:
  def now(): Long = java.time.Instant.now().toEpochMilli
""",
      "jvm/Handlers.scala" -> """package app
import marcel.handlers.{CommandHandler, LiveQueryHandler}
object Record extends CommandHandler[Any, Any, Unit, Any, Any]:
  def handle(ports: Unit): Unit =
    val _ = Clock.now()
object Read extends LiveQueryHandler[Any, Any, Unit, Unit, Long]:
  def run(args: Unit, proof: Unit): Long = Clock.now()
"""
    ) { (_, inspection) =>
      val issues = AppWorkspace.ran(inspection.effectBoundary)
      assertEquals(
        issues.map(issue => (issue.code, issue.source)),
        List.fill(2)(
          InspectionCode.DirectIoInHandler -> Some(SourceLocation("shared/Clock.scala", 3))
        ),
        clues(issues)
      )
      assert(
        issues.exists(issue =>
          issue.message.contains("Record.handle → Clock.now") &&
            issue.hint.exists(_.contains("Effect port"))
        ),
        clues(issues)
      )
      assert(
        issues.exists(issue =>
          issue.message.contains("Read.run → Clock.now") &&
            issue.hint.exists(_.contains("pass the date as an argument"))
        ),
        clues(issues)
      )
    }
  }

  test("a helper keeps each call's port origin and async context") {
    AppWorkspace.inspectedJvm("marcel-helper-port-context")(
      "shared/Capability.scala" -> """package marcel.effects
final class ReadEffect
""",
      "jvm/Marcel.scala" -> """package marcel

package handlers {
trait CommandHandler[S, Auth, Ports, A, P]:
  protected given marcel.effects.ReadEffect = new marcel.effects.ReadEffect
  def handle(ports: Ports): Unit
}
""",
      "jvm/Billing.scala" -> """package app
import java.nio.file.{Files, Path}
import marcel.effects.ReadEffect
final class BillingPort:
  def charge_!()(using ReadEffect): Unit =
    val _ = Files.exists(Path.of("adapter"))
  def unguarded(): Unit =
    val _ = Files.exists(Path.of("unguarded"))
final class AppEffects(val billing: BillingPort)
object Billing:
  val global = new BillingPort
  def send(label: String)(using port: BillingPort, effect: ReadEffect): Unit =
    port.charge_!()
""",
      "jvm/Handlers.scala" -> """package app
import marcel.handlers.CommandHandler
import scala.concurrent.{ExecutionContext, Future}
object Charge extends CommandHandler[Any, Any, AppEffects, Any, Any]:
  private given ExecutionContext = ExecutionContext.global
  def handle(ports: AppEffects): Unit =
    val billing = ports.billing
    def send(): Unit = Billing.send("local")(using effect = summon, port = billing)
    send()
    Billing.send("global")(using port = Billing.global, effect = summon)
    val _ = Future { Billing.send("async")(using port = billing, effect = summon) }
    billing.unguarded()
"""
    ) { (_, inspection) =>
      val issues = AppWorkspace.ran(inspection.effectBoundary)
      assertEquals(
        issues.map(issue => (issue.code, issue.source)),
        List(
          (InspectionCode.DirectIoInHandler, Some(SourceLocation("jvm/Billing.scala", 8))),
          (InspectionCode.EffectCallAsyncBoundary, Some(SourceLocation("jvm/Billing.scala", 13))),
          (InspectionCode.EffectPortReceiverBypass, Some(SourceLocation("jvm/Billing.scala", 13)))
        ),
        clues(issues)
      )
      assert(
        issues.tail.forall(
          _.message.contains("Charge.handle → Billing.send → BillingPort.charge_!")
        ),
        clues(issues)
      )
    }
  }

  test("semantic boundary rejects resolved AppSecrets captured by async work constructors") {
    val root = WorkspaceLayout(Files.createTempDirectory("marcel-async-secret-boundary"))
    def write(relative: String, value: String): Unit =
      val path = root.resolve(relative)
      Files.createDirectories(path.getParent)
      Files.writeString(path, value, StandardCharsets.UTF_8)

    write("project.scala", "//> using scala 3.9.0\n//> using jvm 25\n")
    write(
      "shared/Marcel.scala",
      """package marcel

package boot {
final case class Secret(name: String):
  def value: Either[String, String] = Right("resolved")
trait AppSecretsBase
final case class ResetCode(value: String)
}

package effects {
trait EffectRequested[Err]
}

package jobs {
trait JobRequested
}

package handlers {
trait CommandHandler[S, Auth, Ports, A, P]:
  def handle(ports: Ports): Unit
}
"""
    )
    write(
      "jvm/Requests.scala",
      """package app
import marcel.boot.*
import marcel.effects.*
import marcel.handlers.*
import marcel.jobs.*

object AppSecrets extends AppSecretsBase:
  val stripe = Secret("STRIPE_SECRET_KEY")

case class ChargeRequested(apiKey: String) extends EffectRequested[Nothing]
case class ReconcileJob(apiKey: String) extends JobRequested
case class ResetRequested(code: ResetCode) extends EffectRequested[Nothing]

object Requests:
  val direct = ChargeRequested(AppSecrets.stripe.value.toOption.get)
  val aliased =
    val key = AppSecrets.stripe.value.toOption.get
    ReconcileJob(key)
  val matched = AppSecrets.stripe.value match
    case Right(key) => ChargeRequested(key)
    case Left(_) => ChargeRequested("unavailable")
  val allowedDomainCode = ResetRequested(ResetCode("domain-code"))

object SecretResolvingHandler extends CommandHandler[Any, Any, Unit, Any, Any]:
  def handle(ports: Unit): Unit =
    val _ = AppSecrets.stripe.value
"""
    )

    val issues = AppWorkspace.ran(AppWorkspace.inspectedJvmAt(root).effectBoundary)
    assertEquals(
      issues.filter(_.code == InspectionCode.AsyncSecretCapture).map(_.source.map(_.file)),
      List(
        Some("jvm/Requests.scala"),
        Some("jvm/Requests.scala"),
        Some("jvm/Requests.scala")
      )
    )
    assertEquals(issues.count(_.code == InspectionCode.DirectIoInHandler), 1)
  }

  test("a live query's run is flagged for reading the clock, with the live-query hint") {
    val root = WorkspaceLayout(Files.createTempDirectory("marcel-live-query-boundary"))
    def write(relative: String, value: String): Unit =
      val path = root.resolve(relative)
      Files.createDirectories(path.getParent)
      Files.writeString(path, value, StandardCharsets.UTF_8)

    write("project.scala", "//> using scala 3.9.0\n//> using jvm 25\n")
    write(
      "shared/Capabilities.scala",
      """package marcel.effects
final class ReadEffect
final class IdempotentWriteEffect
"""
    )
    write(
      "shared/Marcel.scala",
      """package marcel

package core {
import java.time.{LocalDate, ZoneOffset}

object AppTime:
  def today(): LocalDate = LocalDate.now(ZoneOffset.UTC)
}

package handlers {
import java.time.{LocalDate, ZoneOffset}

abstract class LiveQueryHandler[S, Auth, A, P, R]:
  def run(args: A, proof: P): R
abstract class PublicLiveQueryHandler[S, Auth, A, R] extends LiveQueryHandler[S, Auth, A, Unit, R]:
  def run(args: A): R
  final def run(args: A, proof: Unit): R = run(args)
}
"""
    )
    write(
      "jvm/LiveQueries.scala",
      """package app
import java.time.{Instant, LocalDate, LocalTime, YearMonth}
import marcel.core.AppTime, marcel.handlers.{LiveQueryHandler, PublicLiveQueryHandler}
import marcel.effects.{IdempotentWriteEffect, ReadEffect}

trait Rates:
  def rate_!()(using ReadEffect): Long

object DayHandler extends LiveQueryHandler[Any, Any, LocalDate, String, Long]:
  def run(args: LocalDate, proof: String): Long = args.toEpochDay

object ClockHandler extends LiveQueryHandler[Any, Any, LocalDate, String, Long]:
  def run(args: LocalDate, proof: String): Long = Instant.now().toEpochMilli

object PublicClockHandler extends PublicLiveQueryHandler[Any, Any, LocalDate, Long]:
  def run(args: LocalDate): Long =
    AppTime.today().toEpochDay +
      LocalTime.now().getHour +
      YearMonth.now().getMonthValue

final class PortHandler(rates: Rates) extends LiveQueryHandler[Any, Any, LocalDate, String, Long]:
  def run(args: LocalDate, proof: String): Long = rates.rate_!()(using ReadEffect())

trait Tags:
  def tag_!()(using IdempotentWriteEffect): Long

final class TagHandler(tags: Tags) extends LiveQueryHandler[Any, Any, LocalDate, String, Long]:
  def run(args: LocalDate, proof: String): Long = tags.tag_!()(using IdempotentWriteEffect())
"""
    )

    val hint =
      "A live query's run reads only db, its arguments and its access proof: pass the date " +
        "as an argument instead of reading the clock, and declare a read of an external " +
        "service or a secret as an external-query."
    val issues = AppWorkspace.ran(AppWorkspace.inspectedJvmAt(root).effectBoundary)
    assertEquals(
      issues.map(issue => (issue.code, issue.source.map(_.line), issue.message)),
      List(
        (
          InspectionCode.DirectIoInHandler,
          Some(13),
          "direct IO call java.time.Instant$.now in a live query's run"
        ),
        (
          InspectionCode.DirectIoInHandler,
          Some(17),
          "direct IO call marcel.core.AppTime$.today in a live query's run"
        ),
        (
          InspectionCode.DirectIoInHandler,
          Some(18),
          "direct IO call java.time.LocalTime$.now in a live query's run"
        ),
        (
          InspectionCode.DirectIoInHandler,
          Some(19),
          "direct IO call java.time.YearMonth$.now in a live query's run"
        ),
        (InspectionCode.DirectIoInHandler, Some(22), "port call rate_! in a live query's run"),
        (InspectionCode.DirectIoInHandler, Some(28), "port call tag_! in a live query's run")
      ),
      clues(issues)
    )
    assertEquals(issues.map(_.hint), List.fill(issues.size)(Some(hint)))
  }
