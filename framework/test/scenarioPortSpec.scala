package marcel.simulator

import java.time.Instant

import marcel.effects.TestOnlyEffectCapabilities.given
import marcel.effects.{
  NonIdempotentWriteEffect,
  Clock,
  EffectCtx,
  EmailError,
  EmailMessageId,
  EmailSender,
  FakeEmailSender,
  FrozenClock,
  PortFailure,
  SentEmail
}
import marcel.async.JobPrincipal
import marcel.boot.Secret
import marcel.core.RefTo
import marcel.effects.TrackedEffect
import marcel.values.Email

import scalatags.Text.Frag

/** The port mechanism seen from an app: the salon declares its own `SalonNotifier`, a scenario
  * installs a fake for it, and the REAL effect handler runs — DB writes land, the Live adapter
  * (whose IO leaf raises) is never reached.
  */
class ScenarioAppPortSpec extends SalonScenarioSuite:

  test("an app-declared port: the real handler runs against the fake and its DB write lands"):
    traceOf(
      seededSalon
        .command("owner", RequestNotificationCommand(ref("slot"), "+5511999990000"))
        .drainEffects(creates = "notification".as[Notification])
        .expect("the notification row points at the slot and carries the number"): world =>
          assert(
            world.entityFor("notification").phone == "+5511999990000",
            "wrong number recorded"
          )
          assert(
            world.entityFor("notification").slotId.value == world.value("slot").value,
            "the notification does not point at the requested slot"
          )
    ).map { trace =>
      // The request the pipeline made, read off the effect's own event — the scenario-level
      // question about a send. The Live adapter raises, so reaching it fails the run instead.
      assertEquals(
        requestedRecipients(trace, "SlotNotificationRequested", "phone"),
        List("+5511999990000")
      )
      assertEquals(trace.firedJobs.map(_.jobType), List("__marcel.EffectExecution"))
      assertEquals(trace.firedJobs.map(_.outcome), List(FiredJobOutcome.Succeeded))
      assertEquals(trace.createdRefs[Notification].size, 1)
    }

  private val needingTheNotifier =
    seededSalon.command("owner", RequestNotificationCommand(ref("slot"), "+5511999990000"))

  /** The same scenario built with no fake for the app's own port. */
  private val unfakedNotifier = SalonApp.scenarioWithoutAppFakes
    .startingAt(t0)
    .register("dono@x.com", as = "owner")
    .command(
      "owner",
      CreateStaffedServiceCommand("Ana", "Corte", 30),
      creates = ("ana".as[Professional], "corte".as[Service])
    )
    .command("owner", OpenWeekCommand(ref("ana"), 1), creates = "slot".as[Slot])
    .command("owner", RequestNotificationCommand(ref("slot"), "+5511999990000"))

  test("a port with no fake installed refuses the run at boot, naming the port"):
    // No third argument: installing nothing is the default, and it refuses rather than calling out.
    unfakedNotifier
      .runOutcome()
      .map {
        case Left(SimulatorError.PortsWithoutFakes(ports)) =>
          assertEquals(ports.toList.map(_.fieldName), List("notifier"))
          assert(
            ports.toList.map(_.portTypeName).forall(_.endsWith("SalonNotifier")),
            ports.toList.map(_.portTypeName).toString
          )
        case other => fail(s"expected a missing-fake refusal, got $other")
      }

  test("run() raises that same refusal rather than running against the Live adapter"):
    interceptIO[SimulatorFailure](unfakedNotifier.run())
      .map { failure =>
        failure.error match
          case SimulatorError.PortsWithoutFakes(ports) =>
            assertEquals(ports.toList.map(_.fieldName), List("notifier"))
          case other => fail(s"expected a missing-fake refusal, got $other")
      }

  test("a Clock fake is refused before boot: the simulator owns the clock"):
    // Every port HAS a fake here — the refusal is about the extra `withPort[Clock]`, whose frozen
    // instant would disconnect `.advance` from the time the app reads.
    needingTheNotifier
      .withPort[Clock](FrozenClock.at(t0))
      .runOutcome()
      .map {
        case Left(SimulatorError.ClockFakeInstalled) => ()
        case other => fail(s"expected the simulator-owned-clock refusal, got $other")
      }

  test("the framework's own EmailSender needs no installation: the simulator ships its fake"):
    // The scenario installs only the app's port, and the email effect still delivers end to end
    // against a Live `ResendEmailSender` that has no API key bound.
    traceOf(
      seededSalon
        .command("owner", RequestReminderCommand(ref("slot"), "vip@x.com"))
        .drainEffects(creates = "reminder".as[Reminder])
    ).map(trace => assertEquals(reminderRecipients(trace), List("vip@x.com")))

/** The other half of the doctrine: what a message SAYS is handler logic, so it is unit-tested by
  * calling the handler directly with a fake port — never read back out of a scenario trace.
  */
class SlotReminderHandlerSpec extends munit.FunSuite:

  private val ctx = EffectCtx(
    trackedEffectId = RefTo[TrackedEffect]("te-reminder"),
    attemptNumber = 1,
    startedAt = Instant.EPOCH,
    principal = JobPrincipal.unprivilegedSystem,
    providerIdempotencyKey = None,
    i18n = marcel.i18n.I18nCatalogs.sourceOnly(marcel.i18n.Locales.frameworkDefault)
  )

  private val request = SlotReminderRequested(RefTo[Slot]("slot-1"), "cliente@x.com")

  private def onlySend(fake: FakeEmailSender): SentEmail =
    fake.sent match
      case single :: Nil => single
      case other => fail(s"expected exactly one send, got ${other.size}")

  test("the reminder is addressed to the contact the request carries"):
    val fake = new FakeEmailSender
    val outcome = SlotReminderHandler.execute(request, ctx, SalonPorts(emailSender = fake))
    assert(outcome.isRight, outcome.toString)
    assertEquals(onlySend(fake).to.value, "cliente@x.com")

  test("the reminder carries the salon's subject and its plain-text twin"):
    val fake = new FakeEmailSender
    val _ = SlotReminderHandler.execute(request, ctx, SalonPorts(emailSender = fake))
    assertEquals(onlySend(fake).subject, SalonRules.reminderSubject)
    assertEquals(onlySend(fake).text, SalonRules.reminderText)
    assert(onlySend(fake).html.contains(SalonRules.reminderText), onlySend(fake).html)

  test("a provider refusal reaches the handler as the port's known error"):
    assertEquals(
      SlotReminderHandler.execute(request, ctx, SalonPorts(emailSender = RefusingEmailSender)),
      Left(PortFailure.Known(EmailError.QuotaExceeded))
    )

/** A sender that refuses every send — the failure arm the handler has to map. */
object RefusingEmailSender extends EmailSender:
  def send_!(
      to: Email,
      subject: String,
      html: Frag,
      text: String,
      from: Option[Email]
  )(using NonIdempotentWriteEffect): Either[PortFailure[EmailError], EmailMessageId] =
    Left(PortFailure.Known(EmailError.QuotaExceeded))

/** The same doctrine for the app-declared port: the scenario proved the effect ran and wrote its
  * row; what the handler HANDS the port is checked here, by calling it directly.
  */
class SlotNotificationHandlerSpec extends munit.FunSuite:

  private val ctx = EffectCtx(
    trackedEffectId = RefTo[TrackedEffect]("te-notification"),
    attemptNumber = 1,
    startedAt = Instant.EPOCH,
    principal = JobPrincipal.unprivilegedSystem,
    providerIdempotencyKey = None,
    i18n = marcel.i18n.I18nCatalogs.sourceOnly(marcel.i18n.Locales.frameworkDefault)
  )

  test("the handler sends the requested number the salon's notification body"):
    val notifier = new FakeSalonNotifier
    val outcome = SlotNotificationHandler.execute(
      SlotNotificationRequested(RefTo[Slot]("slot-1"), "+5511999990000"),
      ctx,
      SalonPorts(notifier = notifier)
    )
    assert(outcome.isRight, outcome.toString)
    assertEquals(notifier.sent, List(SentText("+5511999990000", SalonRules.notificationBody)))

  test("a provider refusal reaches the handler as the port's known error, not a success"):
    val outcome = SlotNotificationHandler.execute(
      SlotNotificationRequested(RefTo[Slot]("slot-1"), "+5511999990000"),
      ctx,
      SalonPorts(notifier = RefusingSalonNotifier)
    )
    assertEquals(outcome, Left(PortFailure.Known(NotifierError.RecipientUnreachable)))

/** A notifier that refuses every send — the failure arm the handler has to map. */
object RefusingSalonNotifier extends SalonNotifier:
  def sendText_!(to: String, body: String)(using
      NonIdempotentWriteEffect
  ): Either[PortFailure[NotifierError], String] =
    Left(PortFailure.Known(NotifierError.RecipientUnreachable))

/** The app's own port, checked without the simulator: the fake answers, the Live raises. */
class SalonNotifierSpec extends munit.FunSuite:

  test("the fake answers with a provider id and never leaves the process"):
    assertEquals(new FakeSalonNotifier().sendText_!("+551199", "hi").isRight, true)

  test("the live adapter is a tripwire: reaching it in a test is an error, not a network call"):
    val raised = intercept[AssertionError](
      LiveSalonNotifier(Secret("SALON_NOTIFIER_KEY", "test")).sendText_!("+551199", "hi")
    )
    assert(raised.getMessage.contains("no fake was substituted"), raised.getMessage)
