package marcel.simulator

import cats.effect.IO
import marcel.effects.{
  NonIdempotentWriteEffect,
  CapturedEffectHandler,
  Clock,
  CommandPortRegistry,
  EffectCtx,
  EmailError,
  EmailMessageId,
  EmailSender,
  PortFakes,
  Random,
  ReconciliationRequired,
  ResendEmailSender,
  RetryPolicy,
  SecureRandomPort,
  SystemClock,
  PortFailure,
  ReconciledOutcome,
  Reconciliation,
  TerminalFailure
}
import marcel.i18n.TestMessages
import marcel.async.AsyncWriteScope
import marcel.boot.{RuntimeOptions, Secret}
import marcel.codec.MarcelCodec
import marcel.core.{CommandSpec, Effect, Entity, EventDraft, OperationError, RefTo}
import marcel.effects.{EffectDeliveryMode, EffectRequested, EffectRequestedMeta}
import marcel.entity.{MarcelEntity, MarcelEntityCompanion, User}
import marcel.handlers.{CommandHandler, ServerQueryHandler}
import marcel.policy.{AccessRule, Invalidation, ReadPolicy, ReadRule, ReadRuleEntry, ReadRules}
import marcel.read.{QuerySpec, TypedDb}
import marcel.rules.{AlreadyPast, TemporalRule, TemporalRuleSet, TemporalRules}
import marcel.server.AppPublicUrl
import marcel.values.Email
import marcel.jobs.AppCron
import marcel.entity.{delete, ephemeral, resolve, unbounded, update}
import scalatags.Text.Frag

import java.time.Instant
import java.util.concurrent.ConcurrentLinkedQueue
import scala.concurrent.duration.DurationInt

/** A small, real Marcel app for the simulator's suites — nothing here is special-cased. Each
  * command exists for a DSL shape: one entity, two of different types, N of the same type, `RefTo`
  * args, a domain refusal, and a temporal rule whose timer emits an email effect.
  */

// --- entities ---------------------------------------------------------------

final case class Professional(
    id: RefTo[Professional],
    createdAt: Instant,
    updatedAt: Instant,
    name: String
) extends Entity[Professional] derives MarcelCodec, MarcelEntity

object Professional extends MarcelEntityCompanion[Professional]

final case class NewProfessional(name: String) derives MarcelCodec

final case class Service(
    id: RefTo[Service],
    createdAt: Instant,
    updatedAt: Instant,
    name: String,
    minutes: Int,
    professionalId: Option[RefTo[Professional]]
) extends Entity[Service] derives MarcelCodec, MarcelEntity:
  def professional(using db: TypedDb[Any]): Option[Professional] = professionalId.resolve

object Service extends MarcelEntityCompanion[Service]

final case class NewService(
    name: String,
    minutes: Int,
    professionalId: Option[RefTo[Professional]]
) derives MarcelCodec

final case class Slot(
    id: RefTo[Slot],
    createdAt: Instant,
    updatedAt: Instant,
    professionalId: RefTo[Professional],
    startsAt: Instant,
    remindAt: Option[Instant],
    bookedById: Option[RefTo[User]],
    bookedEmail: Option[String]
) extends Entity[Slot] derives MarcelCodec, MarcelEntity:
  def professional(using db: TypedDb[Any]): Option[Professional] = professionalId.resolve
  def bookedBy(using db: TypedDb[Any]): Option[User] = bookedById.resolve

object Slot extends MarcelEntityCompanion[Slot]

final case class NewSlot(
    professionalId: RefTo[Professional],
    startsAt: Instant,
    remindAt: Option[Instant],
    bookedById: Option[RefTo[User]],
    bookedEmail: Option[String]
) derives MarcelCodec

final case class Reminder(
    id: RefTo[Reminder],
    createdAt: Instant,
    updatedAt: Instant,
    slotId: RefTo[Slot],
    sentTo: String
) extends Entity[Reminder] derives MarcelCodec, MarcelEntity:
  def slot(using db: TypedDb[Any]): Option[Slot] = slotId.resolve

object Reminder extends MarcelEntityCompanion[Reminder]

final case class NewReminder(slotId: RefTo[Slot], sentTo: String) derives MarcelCodec

final case class Notification(
    id: RefTo[Notification],
    createdAt: Instant,
    updatedAt: Instant,
    slotId: RefTo[Slot],
    phone: String
) extends Entity[Notification] derives MarcelCodec, MarcelEntity:
  def slot(using db: TypedDb[Any]): Option[Slot] = slotId.resolve

object Notification extends MarcelEntityCompanion[Notification]

final case class NewNotification(slotId: RefTo[Slot], phone: String) derives MarcelCodec

/** `GET /__marcel/db` leaves this `@unbounded` entity out of its snapshot. */
@unbounded
final case class FeedPost(
    id: RefTo[FeedPost],
    createdAt: Instant,
    updatedAt: Instant,
    professionalId: RefTo[Professional],
    body: String
) extends Entity[FeedPost] derives MarcelCodec, MarcelEntity:
  def professional(using db: TypedDb[Any]): Option[Professional] = professionalId.resolve

object FeedPost extends MarcelEntityCompanion[FeedPost]

final case class NewFeedPost(professionalId: RefTo[Professional], body: String) derives MarcelCodec

// --- an app-declared port ---------------------------------------------------

trait SalonNotifier:
  def sendText_!(to: String, body: String)(using
      NonIdempotentWriteEffect
  ): Either[PortFailure[NotifierError], String]

/** The Live adapter, standing in for the vendor SDK. Its IO leaf is a tripwire instead of a real
  * call: any scenario that reaches it has lost the port substitution, and says so loudly.
  */
class LiveSalonNotifier(apiKey: Secret) extends SalonNotifier derives Effect:

  final def endpoint: String = "https://example.invalid/messages"

  def sendText_!(to: String, body: String)(using
      NonIdempotentWriteEffect
  ): Either[PortFailure[NotifierError], String] =
    throw new AssertionError(
      s"the live salon notifier was called (to=$to, key=${apiKey.name}) — no fake was substituted"
    )

/** One text the fake was handed. */
final case class SentText(to: String, body: String)

/** The fake a scenario installs, recording what it was asked to send. A SCENARIO never reads that
  * log — it asserts on the effect's request payload and on the rows the handler wrote. The record
  * is for the unit test that calls the handler directly, which is where message content belongs.
  * Per Effect rule 5 the log is a `val` queue, not a `var`.
  */
final class FakeSalonNotifier extends LiveSalonNotifier(Secret("SALON_NOTIFIER_KEY", "test")):

  private val log: ConcurrentLinkedQueue[SentText] = new ConcurrentLinkedQueue[SentText]()

  override def sendText_!(to: String, body: String)(using
      NonIdempotentWriteEffect
  ): Either[PortFailure[NotifierError], String] =
    log.add(SentText(to, body))
    Right(s"fake-${to.hashCode}")

  def sent: List[SentText] =
    import scala.jdk.CollectionConverters.*
    log.iterator.asScala.toList

enum NotifierError derives MarcelCodec:
  case RecipientUnreachable
  case Other(code: String)

// --- effects registries -----------------------------------------------------

/** `random` is what makes the salon's confirmation codes APP-computed: a scenario cannot spell one
  * when it is built, only read it back off the row the handler wrote. The simulator installs its
  * seeded fake over the Live port like it does for the clock.
  */
final case class SalonCommandPorts(
    clock: Clock = SystemClock,
    random: Random = SecureRandomPort
)

/** Wired exactly as production would be: both ports hold their Live adapters, and the simulator is
  * what puts fakes in their place.
  */
final case class SalonPorts(
    clock: Clock = SystemClock,
    emailSender: EmailSender =
      ResendEmailSender(apiKey = ResendEmailSender.apiKey, from = ResendEmailSender.from),
    notifier: SalonNotifier = LiveSalonNotifier(Secret("SALON_NOTIFIER_KEY", "vendor API key"))
)

// --- commands ---------------------------------------------------------------

final case class CreateProfessionalCommand(name: String) derives MarcelCodec

object CreateProfessionalCommand extends CommandSpec[Any, Unit, CreateProfessionalCommand, User]:
  def access: AccessRule[Any, Unit, CreateProfessionalCommand, User] =
    AccessRule.authenticated[Any, CreateProfessionalCommand]
  def validate(
      args: CreateProfessionalCommand,
      db: TypedDb[Any],
      clock: Clock
  ): List[OperationError] = Nil
  def optimisticHint(args: CreateProfessionalCommand, db: TypedDb[Any]): List[EventDraft] = Nil

object CreateProfessionalHandler
    extends CommandHandler[Any, Unit, SalonCommandPorts, CreateProfessionalCommand, User](
      CreateProfessionalCommand
    ):
  def handle(args: CreateProfessionalCommand, proof: User, ports: SalonCommandPorts)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] =
    Right(List(Professional.create(NewProfessional(args.name)).draft))

final case class PostToFeedCommand(professionalId: RefTo[Professional], body: String)
    derives MarcelCodec

object PostToFeedCommand extends CommandSpec[Any, Unit, PostToFeedCommand, User]:
  def access: AccessRule[Any, Unit, PostToFeedCommand, User] =
    AccessRule.authenticated[Any, PostToFeedCommand]
  def validate(args: PostToFeedCommand, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
  def optimisticHint(args: PostToFeedCommand, db: TypedDb[Any]): List[EventDraft] = Nil

object PostToFeedHandler
    extends CommandHandler[Any, Unit, SalonCommandPorts, PostToFeedCommand, User](
      PostToFeedCommand
    ):
  def handle(args: PostToFeedCommand, proof: User, ports: SalonCommandPorts)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] =
    Right(List(FeedPost.create(NewFeedPost(args.professionalId, args.body)).draft))

final case class CreateServiceCommand(name: String, minutes: Int) derives MarcelCodec

/** Validates TWO independent rules, so one bad payload can be refused with two codes at once —
  * which is what an exact `expecting = RejectedWith(code)` has to fail on rather than match a
  * subset of.
  */
object CreateServiceCommand extends CommandSpec[Any, Unit, CreateServiceCommand, User]:
  def access: AccessRule[Any, Unit, CreateServiceCommand, User] =
    AccessRule.authenticated[Any, CreateServiceCommand]
  def validate(args: CreateServiceCommand, db: TypedDb[Any], clock: Clock): List[OperationError] =
    List(
      Option.when(args.name.isEmpty)(
        OperationError.Form("EMPTY_NAME", TestMessages.text("A service needs a name."))
      ),
      Option.when(args.minutes <= 0)(
        OperationError.Form(
          "NONPOSITIVE_MINUTES",
          TestMessages.text("A service needs a positive duration.")
        )
      )
    ).flatten
  def optimisticHint(args: CreateServiceCommand, db: TypedDb[Any]): List[EventDraft] = Nil

object CreateServiceHandler
    extends CommandHandler[Any, Unit, SalonCommandPorts, CreateServiceCommand, User](
      CreateServiceCommand
    ):
  def handle(args: CreateServiceCommand, proof: User, ports: SalonCommandPorts)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] =
    Right(List(Service.create(NewService(args.name, args.minutes, None)).draft))

final case class CreateStaffedServiceCommand(
    professionalName: String,
    serviceName: String,
    minutes: Int
) derives MarcelCodec

object CreateStaffedServiceCommand
    extends CommandSpec[Any, Unit, CreateStaffedServiceCommand, User]:
  def access: AccessRule[Any, Unit, CreateStaffedServiceCommand, User] =
    AccessRule.authenticated[Any, CreateStaffedServiceCommand]
  def validate(
      args: CreateStaffedServiceCommand,
      db: TypedDb[Any],
      clock: Clock
  ): List[OperationError] = Nil
  def optimisticHint(args: CreateStaffedServiceCommand, db: TypedDb[Any]): List[EventDraft] = Nil

object CreateStaffedServiceHandler
    extends CommandHandler[Any, Unit, SalonCommandPorts, CreateStaffedServiceCommand, User](
      CreateStaffedServiceCommand
    ):
  def handle(args: CreateStaffedServiceCommand, proof: User, ports: SalonCommandPorts)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] =
    val created = Professional.create(NewProfessional(args.professionalName))
    val service =
      Service.create(NewService(args.serviceName, args.minutes, Some(created.entity.id)))
    Right(List(created.draft, service.draft))

final case class AssignServiceCommand(
    professionalId: RefTo[Professional],
    serviceId: RefTo[Service]
) derives MarcelCodec

object AssignServiceCommand extends CommandSpec[Any, Unit, AssignServiceCommand, User]:
  def access: AccessRule[Any, Unit, AssignServiceCommand, User] =
    AccessRule.authenticated[Any, AssignServiceCommand]
  def validate(args: AssignServiceCommand, db: TypedDb[Any], clock: Clock): List[OperationError] =
    Nil
  def optimisticHint(args: AssignServiceCommand, db: TypedDb[Any]): List[EventDraft] = Nil

object AssignServiceHandler
    extends CommandHandler[Any, Unit, SalonCommandPorts, AssignServiceCommand, User](
      AssignServiceCommand
    ):
  def handle(args: AssignServiceCommand, proof: User, ports: SalonCommandPorts)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] =
    db.view[Service]
      .find(args.serviceId)
      .toRight(
        OperationError.Form("UNKNOWN_SERVICE", TestMessages.text("That service does not exist."))
      )
      .map(service =>
        List(service.update(_.copy(professionalId = Some(args.professionalId))).draft)
      )

/** A `RefTo` inside a NESTED object and a `RefTo` inside an ARRAY, in one payload — the two
  * placements `ScenarioRef.substitute` promises to reach that a top-level field does not prove.
  */
final case class ServiceAssignment(
    professionalId: RefTo[Professional],
    serviceIds: List[RefTo[Service]]
) derives MarcelCodec

final case class AssignServicesCommand(assignment: ServiceAssignment) derives MarcelCodec

object AssignServicesCommand extends CommandSpec[Any, Unit, AssignServicesCommand, User]:
  def access: AccessRule[Any, Unit, AssignServicesCommand, User] =
    AccessRule.authenticated[Any, AssignServicesCommand]
  def validate(args: AssignServicesCommand, db: TypedDb[Any], clock: Clock): List[OperationError] =
    Nil
  def optimisticHint(args: AssignServicesCommand, db: TypedDb[Any]): List[EventDraft] = Nil

object AssignServicesHandler
    extends CommandHandler[Any, Unit, SalonCommandPorts, AssignServicesCommand, User](
      AssignServicesCommand
    ):
  def handle(args: AssignServicesCommand, proof: User, ports: SalonCommandPorts)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] =
    args.assignment.serviceIds
      .foldLeft[Either[OperationError, List[EventDraft]]](Right(Nil)) { (drafts, serviceId) =>
        drafts.flatMap(assembled =>
          db.view[Service]
            .find(serviceId)
            .toRight(
              OperationError
                .Form("UNKNOWN_SERVICE", TestMessages.text("That service does not exist."))
            )
            .map(service =>
              assembled :+ service
                .update(_.copy(professionalId = Some(args.assignment.professionalId)))
                .draft
            )
        )
      }

/** Deletes a professional — what lets a scenario observe a binding whose row is GONE: `value` still
  * answers, `entityFor` fails to decode the `Json.Null` observation.
  */
final case class RemoveProfessionalCommand(professionalId: RefTo[Professional]) derives MarcelCodec

object RemoveProfessionalCommand extends CommandSpec[Any, Unit, RemoveProfessionalCommand, User]:
  def access: AccessRule[Any, Unit, RemoveProfessionalCommand, User] =
    AccessRule.authenticated[Any, RemoveProfessionalCommand]
  def validate(
      args: RemoveProfessionalCommand,
      db: TypedDb[Any],
      clock: Clock
  ): List[OperationError] = Nil
  def optimisticHint(args: RemoveProfessionalCommand, db: TypedDb[Any]): List[EventDraft] = Nil

object RemoveProfessionalHandler
    extends CommandHandler[Any, Unit, SalonCommandPorts, RemoveProfessionalCommand, User](
      RemoveProfessionalCommand
    ):
  def handle(args: RemoveProfessionalCommand, proof: User, ports: SalonCommandPorts)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] =
    db.view[Professional]
      .find(args.professionalId)
      .toRight(
        OperationError.Form(
          "UNKNOWN_PROFESSIONAL",
          TestMessages.text("That professional does not exist.")
        )
      )
      .map(professional => List(professional.delete))

final case class RemoveSlotCommand(slotId: RefTo[Slot]) derives MarcelCodec

object RemoveSlotCommand extends CommandSpec[Any, Unit, RemoveSlotCommand, User]:
  def access: AccessRule[Any, Unit, RemoveSlotCommand, User] =
    AccessRule.authenticated[Any, RemoveSlotCommand]
  def validate(args: RemoveSlotCommand, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
  def optimisticHint(args: RemoveSlotCommand, db: TypedDb[Any]): List[EventDraft] = Nil

object RemoveSlotHandler
    extends CommandHandler[Any, Unit, SalonCommandPorts, RemoveSlotCommand, User](
      RemoveSlotCommand
    ):
  def handle(args: RemoveSlotCommand, proof: User, ports: SalonCommandPorts)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] =
    db.view[Slot]
      .find(args.slotId)
      .toRight(
        OperationError.Form("UNKNOWN_SLOT", TestMessages.text("That slot does not exist."))
      )
      .map(slot => List(slot.delete))

/** Requests the reminder effect DIRECTLY from a command — no timer in between — so
  * `.drainEffects()` has a pending effect to deliver without a `.fireDue()` first.
  */
final case class RequestReminderCommand(slotId: RefTo[Slot], contactEmail: String)
    derives MarcelCodec

object RequestReminderCommand extends CommandSpec[Any, Unit, RequestReminderCommand, User]:
  def access: AccessRule[Any, Unit, RequestReminderCommand, User] =
    AccessRule.authenticated[Any, RequestReminderCommand]
  def validate(args: RequestReminderCommand, db: TypedDb[Any], clock: Clock): List[OperationError] =
    Nil
  def optimisticHint(args: RequestReminderCommand, db: TypedDb[Any]): List[EventDraft] = Nil

object RequestReminderHandler
    extends CommandHandler[Any, Unit, SalonCommandPorts, RequestReminderCommand, User](
      RequestReminderCommand
    ):
  def handle(args: RequestReminderCommand, proof: User, ports: SalonCommandPorts)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] =
    Right(List(EffectRequested.toDraft(SlotReminderRequested(args.slotId, args.contactEmail))))

/** The app-declared port's whole path: a command asks for the notification, the effect handler
  * calls `effects.notifier` and writes a row on success.
  */
final case class SlotNotificationRequested(slotId: RefTo[Slot], phone: String)
    extends EffectRequested[NotifierError] derives MarcelCodec

given EffectRequestedMeta[SlotNotificationRequested] =
  EffectRequested.captured[SlotNotificationRequested](EffectDeliveryMode.AtMostOnce)

object SlotNotificationHandler
    extends CapturedEffectHandler[
      Any,
      SalonPorts,
      SlotNotificationRequested,
      NotifierError,
      String
    ]:

  override def systemWriteScope: AsyncWriteScope =
    AsyncWriteScope.ofEntities(MarcelEntity.of[Notification].name)

  def execute(req: SlotNotificationRequested, ctx: EffectCtx, ports: SalonPorts)(using
      cap: NonIdempotentWriteEffect
  ): Either[PortFailure[NotifierError], String] =
    ports.notifier
      .sendText_!(to = req.phone, body = SalonRules.notificationBody)

  def onSucceeded(req: SlotNotificationRequested, ctx: EffectCtx, result: String)(using
      db: TypedDb[Any]
  ): List[EventDraft] =
    List(Notification.create(NewNotification(req.slotId, req.phone)).draft)

  def onSkipped(req: SlotNotificationRequested, ctx: EffectCtx, reason: String)(using
      db: TypedDb[Any]
  ): List[EventDraft] = Nil

  def onTerminalFailure(
      req: SlotNotificationRequested,
      ctx: EffectCtx,
      failure: TerminalFailure[NotifierError]
  )(using
      db: TypedDb[Any]
  ): List[EventDraft] = Nil

  def onNeedsManualReconciliation(
      req: SlotNotificationRequested,
      ctx: EffectCtx,
      required: ReconciliationRequired
  )(using
      db: TypedDb[Any]
  ): List[EventDraft] = Nil

final case class RequestNotificationCommand(slotId: RefTo[Slot], phone: String) derives MarcelCodec

object RequestNotificationCommand extends CommandSpec[Any, Unit, RequestNotificationCommand, User]:
  def access: AccessRule[Any, Unit, RequestNotificationCommand, User] =
    AccessRule.authenticated[Any, RequestNotificationCommand]
  def validate(
      args: RequestNotificationCommand,
      db: TypedDb[Any],
      clock: Clock
  ): List[OperationError] = Nil
  def optimisticHint(args: RequestNotificationCommand, db: TypedDb[Any]): List[EventDraft] = Nil

object RequestNotificationHandler
    extends CommandHandler[Any, Unit, SalonCommandPorts, RequestNotificationCommand, User](
      RequestNotificationCommand
    ):
  def handle(args: RequestNotificationCommand, proof: User, ports: SalonCommandPorts)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] =
    Right(List(EffectRequested.toDraft(SlotNotificationRequested(args.slotId, args.phone))))

/** An effect whose provider always refuses: the worker settles the job as `JobFailed` and schedules
  * a retry, which is exactly the shape a step must refuse instead of reading as quiescence.
  */
final case class RefusedDeliveryRequested(note: String) extends EffectRequested[Nothing]
    derives MarcelCodec

given EffectRequestedMeta[RefusedDeliveryRequested] =
  EffectRequested.captured[RefusedDeliveryRequested](EffectDeliveryMode.AtMostOnce)

object RefusedDeliveryHandler
    extends CapturedEffectHandler[Any, SalonPorts, RefusedDeliveryRequested, Nothing, String]:

  // The default policy's full jitter can land the retry on the frozen clock's instant.
  override def retryPolicy: RetryPolicy = RetryPolicy.fixed(maxAttempts = 5, delayMs = 1000L)

  def execute(req: RefusedDeliveryRequested, ctx: EffectCtx, ports: SalonPorts)(using
      cap: NonIdempotentWriteEffect
  ): Either[PortFailure[Nothing], String] =
    Left(PortFailure.NotSent(s"the provider refused: ${req.note}"))

  def onSucceeded(req: RefusedDeliveryRequested, ctx: EffectCtx, result: String)(using
      db: TypedDb[Any]
  ): List[EventDraft] = Nil

  def onSkipped(req: RefusedDeliveryRequested, ctx: EffectCtx, reason: String)(using
      db: TypedDb[Any]
  ): List[EventDraft] = Nil

  def onTerminalFailure(
      req: RefusedDeliveryRequested,
      ctx: EffectCtx,
      failure: TerminalFailure[Nothing]
  )(using
      db: TypedDb[Any]
  ): List[EventDraft] = Nil

  def onNeedsManualReconciliation(
      req: RefusedDeliveryRequested,
      ctx: EffectCtx,
      required: ReconciliationRequired
  )(using
      db: TypedDb[Any]
  ): List[EventDraft] = Nil

final case class RequestRefusedDeliveryCommand(note: String) derives MarcelCodec

object RequestRefusedDeliveryCommand
    extends CommandSpec[Any, Unit, RequestRefusedDeliveryCommand, User]:
  def access: AccessRule[Any, Unit, RequestRefusedDeliveryCommand, User] =
    AccessRule.authenticated[Any, RequestRefusedDeliveryCommand]
  def validate(
      args: RequestRefusedDeliveryCommand,
      db: TypedDb[Any],
      clock: Clock
  ): List[OperationError] = Nil
  def optimisticHint(args: RequestRefusedDeliveryCommand, db: TypedDb[Any]): List[EventDraft] = Nil

object RequestRefusedDeliveryHandler
    extends CommandHandler[Any, Unit, SalonCommandPorts, RequestRefusedDeliveryCommand, User](
      RequestRefusedDeliveryCommand
    ):
  def handle(args: RequestRefusedDeliveryCommand, proof: User, ports: SalonCommandPorts)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] =
    Right(List(EffectRequested.toDraft(RefusedDeliveryRequested(args.note))))

final case class FlakyDeliveryRequested(note: String) extends EffectRequested[Nothing]
    derives MarcelCodec

given EffectRequestedMeta[FlakyDeliveryRequested] =
  EffectRequested.captured[FlakyDeliveryRequested](EffectDeliveryMode.AtMostOnce)

object FlakyDeliveryHandler
    extends CapturedEffectHandler[Any, SalonPorts, FlakyDeliveryRequested, Nothing, String]:

  override def retryPolicy: RetryPolicy = RetryPolicy.fixed(maxAttempts = 2, delayMs = 0L)

  def execute(req: FlakyDeliveryRequested, ctx: EffectCtx, ports: SalonPorts)(using
      cap: NonIdempotentWriteEffect
  ): Either[PortFailure[Nothing], String] =
    if ctx.attemptNumber == 1 then Left(PortFailure.NotSent(s"the provider was busy: ${req.note}"))
    else Right(req.note)

  def onSucceeded(req: FlakyDeliveryRequested, ctx: EffectCtx, result: String)(using
      db: TypedDb[Any]
  ): List[EventDraft] = Nil

  def onSkipped(req: FlakyDeliveryRequested, ctx: EffectCtx, reason: String)(using
      db: TypedDb[Any]
  ): List[EventDraft] = Nil

  def onTerminalFailure(
      req: FlakyDeliveryRequested,
      ctx: EffectCtx,
      failure: TerminalFailure[Nothing]
  )(using db: TypedDb[Any]): List[EventDraft] = Nil

  def onNeedsManualReconciliation(
      req: FlakyDeliveryRequested,
      ctx: EffectCtx,
      required: ReconciliationRequired
  )(using db: TypedDb[Any]): List[EventDraft] = Nil

final case class RequestFlakyDeliveryCommand(note: String) derives MarcelCodec

object RequestFlakyDeliveryCommand
    extends CommandSpec[Any, Unit, RequestFlakyDeliveryCommand, User]:
  def access: AccessRule[Any, Unit, RequestFlakyDeliveryCommand, User] =
    AccessRule.authenticated[Any, RequestFlakyDeliveryCommand]
  def validate(
      args: RequestFlakyDeliveryCommand,
      db: TypedDb[Any],
      clock: Clock
  ): List[OperationError] = Nil
  def optimisticHint(args: RequestFlakyDeliveryCommand, db: TypedDb[Any]): List[EventDraft] = Nil

object RequestFlakyDeliveryHandler
    extends CommandHandler[Any, Unit, SalonCommandPorts, RequestFlakyDeliveryCommand, User](
      RequestFlakyDeliveryCommand
    ):
  def handle(args: RequestFlakyDeliveryCommand, proof: User, ports: SalonCommandPorts)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] =
    Right(List(EffectRequested.toDraft(FlakyDeliveryRequested(args.note))))

final case class UncertainDeliveryRequested(note: String)
    extends EffectRequested[marcel.test.TestRefusal] derives MarcelCodec

given EffectRequestedMeta[UncertainDeliveryRequested] =
  EffectRequested.captured[UncertainDeliveryRequested](EffectDeliveryMode.AtMostOnce)

object UncertainDeliveryHandler
    extends CapturedEffectHandler[
      Any,
      SalonPorts,
      UncertainDeliveryRequested,
      marcel.test.TestRefusal,
      String
    ]:

  override def retryPolicy: RetryPolicy = RetryPolicy.none

  override def reconciliation: Reconciliation[
    Any,
    SalonPorts,
    UncertainDeliveryRequested,
    marcel.test.TestRefusal,
    String
  ] =
    Reconciliation.automatic(RetryPolicy.fixed(maxAttempts = 2, delayMs = 60000L))((req, _, _) =>
      Right(req.note match
        case "pending" => None
        case "lost" =>
          Some(ReconciledOutcome.Failed(marcel.test.TestRefusal.Refused("the provider lost it")))
        case delivered => Some(ReconciledOutcome.Succeeded(delivered)))
    )

  def execute(req: UncertainDeliveryRequested, ctx: EffectCtx, ports: SalonPorts)(using
      cap: NonIdempotentWriteEffect
  ): Either[PortFailure[marcel.test.TestRefusal], String] =
    marcel.test.ProviderPhase.registeredAnswer(Left(PortFailure.OutcomeUnknown("timed out")))

  def onSucceeded(req: UncertainDeliveryRequested, ctx: EffectCtx, result: String)(using
      db: TypedDb[Any]
  ): List[EventDraft] = Nil

  def onSkipped(req: UncertainDeliveryRequested, ctx: EffectCtx, reason: String)(using
      db: TypedDb[Any]
  ): List[EventDraft] = Nil

  def onTerminalFailure(
      req: UncertainDeliveryRequested,
      ctx: EffectCtx,
      failure: TerminalFailure[marcel.test.TestRefusal]
  )(using db: TypedDb[Any]): List[EventDraft] = Nil

  def onNeedsManualReconciliation(
      req: UncertainDeliveryRequested,
      ctx: EffectCtx,
      required: ReconciliationRequired
  )(using db: TypedDb[Any]): List[EventDraft] = Nil

final case class RequestUncertainDeliveryCommand(note: String) derives MarcelCodec

object RequestUncertainDeliveryCommand
    extends CommandSpec[Any, Unit, RequestUncertainDeliveryCommand, User]:
  def access: AccessRule[Any, Unit, RequestUncertainDeliveryCommand, User] =
    AccessRule.authenticated[Any, RequestUncertainDeliveryCommand]
  def validate(
      args: RequestUncertainDeliveryCommand,
      db: TypedDb[Any],
      clock: Clock
  ): List[OperationError] = Nil
  def optimisticHint(args: RequestUncertainDeliveryCommand, db: TypedDb[Any]): List[EventDraft] =
    Nil

object RequestUncertainDeliveryHandler
    extends CommandHandler[Any, Unit, SalonCommandPorts, RequestUncertainDeliveryCommand, User](
      RequestUncertainDeliveryCommand
    ):
  def handle(args: RequestUncertainDeliveryCommand, proof: User, ports: SalonCommandPorts)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] =
    Right(List(EffectRequested.toDraft(UncertainDeliveryRequested(args.note))))

/** Throws instead of answering. The runtime's own guard converts a handler throw into a persisted
  * `HANDLER_THREW` rejection, so a scenario must report that refusal — never crash the run.
  */
final case class ExplodeCommand(reason: String) derives MarcelCodec

object ExplodeCommand extends CommandSpec[Any, Unit, ExplodeCommand, User]:
  def access: AccessRule[Any, Unit, ExplodeCommand, User] =
    AccessRule.authenticated[Any, ExplodeCommand]
  def validate(args: ExplodeCommand, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
  def optimisticHint(args: ExplodeCommand, db: TypedDb[Any]): List[EventDraft] = Nil

object ExplodeHandler
    extends CommandHandler[Any, Unit, SalonCommandPorts, ExplodeCommand, User](ExplodeCommand):
  def handle(args: ExplodeCommand, proof: User, ports: SalonCommandPorts)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] =
    throw new IllegalStateException(args.reason)

/** Creates N entities of the SAME type — what `asAllOf` exists for. Each slot carries a reminder
  * time one hour before it starts, which is what the temporal rule fires on.
  */
final case class OpenWeekCommand(professionalId: RefTo[Professional], slots: Int)
    derives MarcelCodec

object OpenWeekCommand extends CommandSpec[Any, Unit, OpenWeekCommand, User]:
  def access: AccessRule[Any, Unit, OpenWeekCommand, User] =
    AccessRule.authenticated[Any, OpenWeekCommand]
  def validate(args: OpenWeekCommand, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
  def optimisticHint(args: OpenWeekCommand, db: TypedDb[Any]): List[EventDraft] = Nil

object OpenWeekHandler
    extends CommandHandler[Any, Unit, SalonCommandPorts, OpenWeekCommand, User](OpenWeekCommand):
  def handle(args: OpenWeekCommand, proof: User, ports: SalonCommandPorts)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] =
    val openedAt = ports.clock.now_!()
    val drafts = (0 until args.slots).toList.map { index =>
      val startsAt = openedAt.plusSeconds((index + 1).toLong * SalonRules.slotSpacingSeconds)
      Slot
        .create(
          NewSlot(
            professionalId = args.professionalId,
            startsAt = startsAt,
            remindAt = Some(startsAt.minusSeconds(SalonRules.reminderLeadSeconds)),
            bookedById = None,
            bookedEmail = None
          )
        )
        .draft
    }
    Right(drafts)

final case class BookSlotCommand(slotId: RefTo[Slot], contactEmail: String) derives MarcelCodec

object BookSlotCommand extends CommandSpec[Any, Unit, BookSlotCommand, User]:
  def access: AccessRule[Any, Unit, BookSlotCommand, User] =
    AccessRule.authenticated[Any, BookSlotCommand]
  def validate(args: BookSlotCommand, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
  def optimisticHint(args: BookSlotCommand, db: TypedDb[Any]): List[EventDraft] = Nil

object BookSlotHandler
    extends CommandHandler[Any, Unit, SalonCommandPorts, BookSlotCommand, User](BookSlotCommand):
  def handle(args: BookSlotCommand, proof: User, ports: SalonCommandPorts)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] =
    val now = ports.clock.now_!()
    db.view[Slot]
      .find(args.slotId)
      .toRight(
        OperationError.Form("UNKNOWN_SLOT", TestMessages.text("That slot does not exist."))
      )
      .flatMap { slot =>
        if slot.startsAt.isBefore(now.plusSeconds(SalonRules.minimumNoticeSeconds)) then
          Left(
            OperationError.Form(
              "MIN_TIME_BEFORE",
              TestMessages.text("Book at least two hours before the appointment.")
            )
          )
        else
          Right(
            List(
              slot
                .update(_.copy(bookedById = Some(proof.id), bookedEmail = Some(args.contactEmail)))
                .draft
            )
          )
      }

// --- cancel-by-code: the flow `commandWith` exists for -------------------------------------

/** The booking a client cancels WITH the code the app gave them. `confirmationCode` is minted by
  * the handler from the `Random` port, so no scenario can spell it when it is built — it can only
  * be read back off this row at run time. `cancelledWith` records the code the cancellation
  * actually carried, so a test can see WHICH code a payload closure passed rather than only that
  * the command was accepted.
  */
final case class Booking(
    id: RefTo[Booking],
    createdAt: Instant,
    updatedAt: Instant,
    slotId: RefTo[Slot],
    contactEmail: String,
    confirmationCode: String,
    cancelledWith: Option[String]
) extends Entity[Booking] derives MarcelCodec, MarcelEntity:
  def slot(using db: TypedDb[Any]): Option[Slot] = slotId.resolve

object Booking extends MarcelEntityCompanion[Booking]

final case class NewBooking(
    slotId: RefTo[Slot],
    contactEmail: String,
    confirmationCode: String,
    cancelledWith: Option[String]
) derives MarcelCodec

final case class ReserveBookingCommand(slotId: RefTo[Slot], contactEmail: String)
    derives MarcelCodec

object ReserveBookingCommand extends CommandSpec[Any, Unit, ReserveBookingCommand, User]:
  def access: AccessRule[Any, Unit, ReserveBookingCommand, User] =
    AccessRule.authenticated[Any, ReserveBookingCommand]
  def validate(args: ReserveBookingCommand, db: TypedDb[Any], clock: Clock): List[OperationError] =
    Nil
  def optimisticHint(args: ReserveBookingCommand, db: TypedDb[Any]): List[EventDraft] = Nil

object ReserveBookingHandler
    extends CommandHandler[Any, Unit, SalonCommandPorts, ReserveBookingCommand, User](
      ReserveBookingCommand
    ):
  def handle(args: ReserveBookingCommand, proof: User, ports: SalonCommandPorts)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] =
    val code = SalonRules.confirmationCodeFrom(ports.random.nextLong_!())
    Right(
      List(
        Booking
          .create(NewBooking(args.slotId, args.contactEmail, code, cancelledWith = None))
          .draft
      )
    )

/** Mints a NEW code for an existing booking — what makes a payload closure's evaluation MOMENT
  * observable: the same closure reads a different code before and after this step.
  */
final case class RotateConfirmationCodeCommand(bookingId: RefTo[Booking]) derives MarcelCodec

object RotateConfirmationCodeCommand
    extends CommandSpec[Any, Unit, RotateConfirmationCodeCommand, User]:
  def access: AccessRule[Any, Unit, RotateConfirmationCodeCommand, User] =
    AccessRule.authenticated[Any, RotateConfirmationCodeCommand]
  def validate(
      args: RotateConfirmationCodeCommand,
      db: TypedDb[Any],
      clock: Clock
  ): List[OperationError] = Nil
  def optimisticHint(args: RotateConfirmationCodeCommand, db: TypedDb[Any]): List[EventDraft] = Nil

object RotateConfirmationCodeHandler
    extends CommandHandler[Any, Unit, SalonCommandPorts, RotateConfirmationCodeCommand, User](
      RotateConfirmationCodeCommand
    ):
  def handle(args: RotateConfirmationCodeCommand, proof: User, ports: SalonCommandPorts)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] =
    db.view[Booking]
      .find(args.bookingId)
      .toRight(
        OperationError.Form("UNKNOWN_BOOKING", TestMessages.text("That booking does not exist."))
      )
      .map(booking =>
        val rotated = SalonRules.confirmationCodeFrom(ports.random.nextLong_!())
        List(booking.update(_.copy(confirmationCode = rotated)).draft)
      )

final case class CancelBookingCommand(bookingId: RefTo[Booking], confirmationCode: String)
    derives MarcelCodec

object CancelBookingCommand extends CommandSpec[Any, Unit, CancelBookingCommand, User]:
  def access: AccessRule[Any, Unit, CancelBookingCommand, User] =
    AccessRule.authenticated[Any, CancelBookingCommand]
  def validate(args: CancelBookingCommand, db: TypedDb[Any], clock: Clock): List[OperationError] =
    Nil
  def optimisticHint(args: CancelBookingCommand, db: TypedDb[Any]): List[EventDraft] = Nil

object CancelBookingHandler
    extends CommandHandler[Any, Unit, SalonCommandPorts, CancelBookingCommand, User](
      CancelBookingCommand
    ):
  def handle(args: CancelBookingCommand, proof: User, ports: SalonCommandPorts)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] =
    db.view[Booking]
      .find(args.bookingId)
      .toRight(
        OperationError.Form("UNKNOWN_BOOKING", TestMessages.text("That booking does not exist."))
      )
      .flatMap(booking =>
        if booking.confirmationCode != args.confirmationCode then
          Left(
            OperationError.Form(
              "WRONG_CONFIRMATION_CODE",
              TestMessages.text("That is not the confirmation code for this booking.")
            )
          )
        else Right(List(booking.update(_.copy(cancelledWith = Some(args.confirmationCode))).draft))
      )

object SalonRules:
  val slotSpacingSeconds: Long = 24L * 60L * 60L
  val shiftEndsAt: Instant = Instant.parse("2026-01-01T16:00:00Z")

  /** Six digits from arbitrary random bits. The sign bit is masked off rather than `Math.abs`-ed:
    * `abs(Long.MinValue)` is still negative, which would produce a code with a `-` in it.
    */
  def confirmationCodeFrom(randomBits: Long): String =
    f"${(randomBits & Long.MaxValue) % 1000000L}%06d"

  /** Deliberately LONGER than the minimum notice, so a legitimate short-notice booking can arm an
    * already-past timer — the case `AlreadyPast` exists to decide.
    */
  val reminderLeadSeconds: Long = 3L * 60L * 60L
  val minimumNoticeSeconds: Long = 2L * 60L * 60L

  val reminderSubject: String = "Your appointment is tomorrow"
  val reminderText: String = "See you soon at the salon."
  val notificationBody: String = "Your appointment is tomorrow. See you soon at the salon."

  /** Scoped import: `scalatags.Text.all.*` exports `id` and `name`, which would shadow this file's
    * entity fields at the top.
    */
  def reminderHtml: Frag =
    import scalatags.Text.all.*
    p(reminderText)

// --- the async side: a timer that asks for an email ------------------------

final case class SlotReminderRequested(slotId: RefTo[Slot], contactEmail: String)
    extends EffectRequested[EmailError] derives MarcelCodec

given EffectRequestedMeta[SlotReminderRequested] =
  EffectRequested.captured[SlotReminderRequested](EffectDeliveryMode.AtMostOnce)

object SlotReminderHandler
    extends CapturedEffectHandler[
      Any,
      SalonPorts,
      SlotReminderRequested,
      EmailError,
      EmailMessageId
    ]:

  // `onSucceeded` writes a `reminder` row under a system principal, so the scope must say so.
  // The name comes from the entity's own derivation: a renamed entity breaks the compile here,
  // not the scope at run time.
  override def systemWriteScope: AsyncWriteScope =
    AsyncWriteScope.ofEntities(MarcelEntity.of[Reminder].name)

  def execute(req: SlotReminderRequested, ctx: EffectCtx, ports: SalonPorts)(using
      cap: NonIdempotentWriteEffect
  ): Either[PortFailure[EmailError], EmailMessageId] =
    ports.emailSender
      .send_!(
        to = Email.unsafe(req.contactEmail),
        subject = SalonRules.reminderSubject,
        html = SalonRules.reminderHtml,
        text = SalonRules.reminderText
      )

  def onSucceeded(req: SlotReminderRequested, ctx: EffectCtx, result: EmailMessageId)(using
      db: TypedDb[Any]
  ): List[EventDraft] =
    List(Reminder.create(NewReminder(req.slotId, req.contactEmail)).draft)

  def onSkipped(req: SlotReminderRequested, ctx: EffectCtx, reason: String)(using
      db: TypedDb[Any]
  ): List[EventDraft] = Nil

  def onTerminalFailure(
      req: SlotReminderRequested,
      ctx: EffectCtx,
      failure: TerminalFailure[EmailError]
  )(using
      db: TypedDb[Any]
  ): List[EventDraft] = Nil

  def onNeedsManualReconciliation(
      req: SlotReminderRequested,
      ctx: EffectCtx,
      required: ReconciliationRequired
  )(using
      db: TypedDb[Any]
  ): List[EventDraft] = Nil

val slotReminderRule =
  TemporalRule
    .at[Slot](_.remindAt, key = "slot-reminder")
    .onlyWhile(_.bookedEmail.isDefined)
    // The WHOLE downstream budget: a system principal carries this scope forward, so declaring
    // only the effect would silently drop the reminder row the handler writes on success.
    .withSystemWriteScope(
      AsyncWriteScope(
        entities = Set(MarcelEntity.of[Reminder].name),
        effects = Set("SlotReminderRequested")
      )
    )
    // A booking inside the reminder window arms an already-due timer; send late rather than drop.
    .ifAlreadyPast(AlreadyPast.FireNow)
    .emit(slot =>
      slot.bookedEmail.toList
        .map(contactEmail => EffectRequested.toDraft(SlotReminderRequested(slot.id, contactEmail)))
    )

// --- a Skip timer: an expiry that must NOT fire when already past at creation ---------------

/** Carries its own expiry instant. The rule flips `isExpired` IN PLACE — no effect, no second
  * entity — so a fired timer is observable as an update a later `expect` reads, and a skipped one
  * as the flag staying false.
  */
final case class Promo(
    id: RefTo[Promo],
    createdAt: Instant,
    updatedAt: Instant,
    name: String,
    expiresAt: Instant,
    isExpired: Boolean
) extends Entity[Promo] derives MarcelCodec, MarcelEntity

object Promo extends MarcelEntityCompanion[Promo]

final case class NewPromo(name: String, expiresAt: Instant, isExpired: Boolean) derives MarcelCodec

/** `expiresInSeconds` may be zero or negative on purpose: a promo whose expiry is already past at
  * creation is exactly the row `AlreadyPast.Skip` exists to decide about.
  */
final case class LaunchPromoCommand(name: String, expiresInSeconds: Long) derives MarcelCodec

object LaunchPromoCommand extends CommandSpec[Any, Unit, LaunchPromoCommand, User]:
  def access: AccessRule[Any, Unit, LaunchPromoCommand, User] =
    AccessRule.authenticated[Any, LaunchPromoCommand]
  def validate(args: LaunchPromoCommand, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
  def optimisticHint(args: LaunchPromoCommand, db: TypedDb[Any]): List[EventDraft] = Nil

object LaunchPromoHandler
    extends CommandHandler[Any, Unit, SalonCommandPorts, LaunchPromoCommand, User](
      LaunchPromoCommand
    ):
  def handle(args: LaunchPromoCommand, proof: User, ports: SalonCommandPorts)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] =
    val expiresAt = ports.clock.now_!().plusSeconds(args.expiresInSeconds)
    Right(List(Promo.create(NewPromo(args.name, expiresAt, isExpired = false)).draft))

val promoExpiryRule =
  TemporalRule
    .at[Promo](_.expiresAt, key = "promo-expiry")
    .onlyWhile(!_.isExpired)
    .withSystemWriteScope(AsyncWriteScope.ofEntities(MarcelEntity.of[Promo].name))
    // A promo that was already over when it was launched never expires "again": Skip arms no
    // timer at all, which is the branch the simulator suite pins against FireNow above.
    .ifAlreadyPast(AlreadyPast.Skip)
    .emit(promo => List(promo.update(_.copy(isExpired = true)).draft))

// --- a DELIBERATELY mis-scoped effect: success events the writer must refuse -----------------

final case class Voucher(
    id: RefTo[Voucher],
    createdAt: Instant,
    updatedAt: Instant,
    code: String,
    expiresAt: Instant,
    isExpired: Boolean
) extends Entity[Voucher] derives MarcelCodec, MarcelEntity

object Voucher extends MarcelEntityCompanion[Voucher]

final case class NewVoucher(code: String, expiresAt: Instant, isExpired: Boolean)
    derives MarcelCodec

final case class IssueVoucherCommand(code: String, validForSeconds: Long) derives MarcelCodec

object IssueVoucherCommand extends CommandSpec[Any, Unit, IssueVoucherCommand, User]:
  def access: AccessRule[Any, Unit, IssueVoucherCommand, User] =
    AccessRule.authenticated[Any, IssueVoucherCommand]
  def validate(args: IssueVoucherCommand, db: TypedDb[Any], clock: Clock): List[OperationError] =
    Nil
  def optimisticHint(args: IssueVoucherCommand, db: TypedDb[Any]): List[EventDraft] = Nil

object IssueVoucherHandler
    extends CommandHandler[Any, Unit, SalonCommandPorts, IssueVoucherCommand, User](
      IssueVoucherCommand
    ):
  def handle(args: IssueVoucherCommand, proof: User, ports: SalonCommandPorts)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] =
    val expiresAt = ports.clock.now_!().plusSeconds(args.validForSeconds)
    Right(List(Voucher.create(NewVoucher(args.code, expiresAt, isExpired = false)).draft))

final case class VoucherExpiryRequested(voucherId: RefTo[Voucher]) extends EffectRequested[Nothing]
    derives MarcelCodec

given EffectRequestedMeta[VoucherExpiryRequested] =
  EffectRequested.captured[VoucherExpiryRequested](EffectDeliveryMode.AtMostOnce)

/** The provider call "succeeds" (there is nothing to call), and `onSucceeded` writes the voucher
  * row — which the upstream rule's budget deliberately does NOT cover, so the writer refuses the
  * completion while the job itself still reports success. This is the one fixture piece that is
  * WRONG on purpose: it exists so the simulator's `EffectCompletionRejected` refusal is reachable
  * from a real scenario.
  */
object VoucherExpiryHandler
    extends CapturedEffectHandler[Any, SalonPorts, VoucherExpiryRequested, Nothing, String]:

  override def systemWriteScope: AsyncWriteScope =
    AsyncWriteScope.ofEntities(MarcelEntity.of[Voucher].name)

  def execute(req: VoucherExpiryRequested, ctx: EffectCtx, ports: SalonPorts)(using
      cap: NonIdempotentWriteEffect
  ): Either[PortFailure[Nothing], String] = Right("expired")

  def onSucceeded(req: VoucherExpiryRequested, ctx: EffectCtx, result: String)(using
      db: TypedDb[Any]
  ): List[EventDraft] =
    db.view[Voucher]
      .find(req.voucherId)
      .toList
      .map(voucher => voucher.update(_.copy(isExpired = true)).draft)

  def onSkipped(req: VoucherExpiryRequested, ctx: EffectCtx, reason: String)(using
      db: TypedDb[Any]
  ): List[EventDraft] = Nil

  def onTerminalFailure(
      req: VoucherExpiryRequested,
      ctx: EffectCtx,
      failure: TerminalFailure[Nothing]
  )(using
      db: TypedDb[Any]
  ): List[EventDraft] = Nil

  def onNeedsManualReconciliation(
      req: VoucherExpiryRequested,
      ctx: EffectCtx,
      required: ReconciliationRequired
  )(using
      db: TypedDb[Any]
  ): List[EventDraft] = Nil

val voucherExpiryRule =
  TemporalRule
    .at[Voucher](_.expiresAt, key = "voucher-expiry")
    .onlyWhile(!_.isExpired)
    // The bug under test: the budget grants the EFFECT but forgets the 'voucher' entity the
    // handler writes on success. The system principal carries this scope forward, intersects it
    // with the handler's, and the intersection covers no entity at all.
    .withSystemWriteScope(AsyncWriteScope(effects = Set("VoucherExpiryRequested")))
    .ifAlreadyPast(AlreadyPast.FireNow)
    .emit(voucher => List(EffectRequested.toDraft(VoucherExpiryRequested(voucher.id))))

// --- a cascading timer: each fired job creates the row that arms the next one ----------------

/** Generation `n` of a chain whose rule, on fire, creates generation `n + 1` with the SAME due
  * instant — already past, so `FireNow` arms it immediately and one `.fireDue()` must drain the
  * whole cascade. `lastGeneration` caps the chain so the cascade quiesces.
  */
final case class ChainLetter(
    id: RefTo[ChainLetter],
    createdAt: Instant,
    updatedAt: Instant,
    generation: Int,
    lastGeneration: Int,
    dueAt: Instant
) extends Entity[ChainLetter] derives MarcelCodec, MarcelEntity

object ChainLetter extends MarcelEntityCompanion[ChainLetter]

final case class NewChainLetter(generation: Int, lastGeneration: Int, dueAt: Instant)
    derives MarcelCodec

final case class StartChainCommand(generations: Int) derives MarcelCodec

object StartChainCommand extends CommandSpec[Any, Unit, StartChainCommand, User]:
  def access: AccessRule[Any, Unit, StartChainCommand, User] =
    AccessRule.authenticated[Any, StartChainCommand]
  def validate(args: StartChainCommand, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
  def optimisticHint(args: StartChainCommand, db: TypedDb[Any]): List[EventDraft] = Nil

object StartChainHandler
    extends CommandHandler[Any, Unit, SalonCommandPorts, StartChainCommand, User](
      StartChainCommand
    ):
  def handle(args: StartChainCommand, proof: User, ports: SalonCommandPorts)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] =
    Right(
      List(
        ChainLetter
          .create(NewChainLetter(1, args.generations, ports.clock.now_!()))
          .draft
      )
    )

val chainLetterRule =
  TemporalRule
    .at[ChainLetter](_.dueAt, key = "chain-letter")
    .withSystemWriteScope(AsyncWriteScope.ofEntities(MarcelEntity.of[ChainLetter].name))
    .ifAlreadyPast(AlreadyPast.FireNow)
    .emit(letter =>
      if letter.generation >= letter.lastGeneration then Nil
      else
        List(
          ChainLetter
            .create(
              NewChainLetter(letter.generation + 1, letter.lastGeneration, letter.dueAt)
            )
            .draft
        )
    )

// --- one code on two fields: what an exact single-error `expecting` must fail on -------------

/** Validates the SAME rule on two independent fields, so one bad payload is refused with one code
  * TWICE. An exact `expecting = RejectedWith(code)` must fail on that — collapsing the repeats
  * would hide the second field quietly starting to fail.
  */
final case class RenameSalonCommand(publicName: String, legalName: String) derives MarcelCodec

object RenameSalonCommand extends CommandSpec[Any, Unit, RenameSalonCommand, User]:
  def access: AccessRule[Any, Unit, RenameSalonCommand, User] =
    AccessRule.authenticated[Any, RenameSalonCommand]
  def validate(args: RenameSalonCommand, db: TypedDb[Any], clock: Clock): List[OperationError] =
    List(
      Option.when(args.publicName.isEmpty)(
        OperationError.Form("EMPTY_NAME", TestMessages.text("The salon needs a public name."))
      ),
      Option.when(args.legalName.isEmpty)(
        OperationError.Form("EMPTY_NAME", TestMessages.text("The salon needs a legal name."))
      )
    ).flatten
  def optimisticHint(args: RenameSalonCommand, db: TypedDb[Any]): List[EventDraft] = Nil

object RenameSalonHandler
    extends CommandHandler[Any, Unit, SalonCommandPorts, RenameSalonCommand, User](
      RenameSalonCommand
    ):
  def handle(args: RenameSalonCommand, proof: User, ports: SalonCommandPorts)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] = Right(Nil)

// --- an ephemeral entity a JOB creates: live-only state the durable log never holds ----------

/** Durable trigger row for the ephemeral flash below: only scenarios that light a beacon ever arm
  * its rule, so the shared app options can carry it without touching other suites.
  */
final case class Beacon(
    id: RefTo[Beacon],
    createdAt: Instant,
    updatedAt: Instant,
    litAt: Instant
) extends Entity[Beacon] derives MarcelCodec, MarcelEntity

object Beacon extends MarcelEntityCompanion[Beacon]

final case class NewBeacon(litAt: Instant) derives MarcelCodec

/** `@ephemeral`: its events flow through the projection and every Commit, but are never persisted
  * to the durable log — exactly the rows a job step's `creates` verification must still see.
  */
@ephemeral
final case class Flash(
    id: RefTo[Flash],
    createdAt: Instant,
    updatedAt: Instant,
    beaconId: RefTo[Beacon]
) extends Entity[Flash] derives MarcelCodec, MarcelEntity:
  def beacon(using db: TypedDb[Any]): Option[Beacon] = beaconId.resolve

object Flash extends MarcelEntityCompanion[Flash]

final case class NewFlash(beaconId: RefTo[Beacon]) derives MarcelCodec

final case class LightBeaconCommand(inSeconds: Long) derives MarcelCodec

object LightBeaconCommand extends CommandSpec[Any, Unit, LightBeaconCommand, User]:
  def access: AccessRule[Any, Unit, LightBeaconCommand, User] =
    AccessRule.authenticated[Any, LightBeaconCommand]
  def validate(args: LightBeaconCommand, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
  def optimisticHint(args: LightBeaconCommand, db: TypedDb[Any]): List[EventDraft] = Nil

object LightBeaconHandler
    extends CommandHandler[Any, Unit, SalonCommandPorts, LightBeaconCommand, User](
      LightBeaconCommand
    ):
  def handle(args: LightBeaconCommand, proof: User, ports: SalonCommandPorts)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] =
    Right(List(Beacon.create(NewBeacon(ports.clock.now_!().plusSeconds(args.inSeconds))).draft))

// --- a validate rule read off the command's clock ------------------------------------------

final case class FileShiftReportCommand(note: String) derives MarcelCodec

object FileShiftReportCommand extends CommandSpec[Any, Unit, FileShiftReportCommand, User]:
  def access: AccessRule[Any, Unit, FileShiftReportCommand, User] =
    AccessRule.authenticated[Any, FileShiftReportCommand]
  def validate(
      args: FileShiftReportCommand,
      db: TypedDb[Any],
      clock: Clock
  ): List[OperationError] =
    if clock.now_!().isBefore(SalonRules.shiftEndsAt) then
      List(
        OperationError.Form(
          "SHIFT_NOT_OVER",
          TestMessages.text("File the shift report after the shift ends at 16:00.")
        )
      )
    else Nil
  def optimisticHint(args: FileShiftReportCommand, db: TypedDb[Any]): List[EventDraft] = Nil

object FileShiftReportHandler
    extends CommandHandler[Any, Unit, SalonCommandPorts, FileShiftReportCommand, User](
      FileShiftReportCommand
    ):
  def handle(args: FileShiftReportCommand, proof: User, ports: SalonCommandPorts)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] =
    Right(Nil)

val beaconFlashRule =
  TemporalRule
    .at[Beacon](_.litAt, key = "beacon-flash")
    .withSystemWriteScope(AsyncWriteScope.ofEntities(MarcelEntity.of[Flash].name))
    .ifAlreadyPast(AlreadyPast.FireNow)
    .emit(beacon => List(Flash.create(NewFlash(beacon.id)).draft))

// --- a cron: boot-armed schedule that must run on the SCENARIO clock -------------------------

final case class Digest(
    id: RefTo[Digest],
    createdAt: Instant,
    updatedAt: Instant,
    title: String
) extends Entity[Digest] derives MarcelCodec, MarcelEntity

object Digest extends MarcelEntityCompanion[Digest]

final case class NewDigest(title: String) derives MarcelCodec

/** Every 2 hours from "now" — and "now" must be the scenario's `startedAt`, not the host's wall
  * clock, or the first run lands months away from the scenario's own timeline.
  */
val digestCron: AppCron = AppCron.every(
  interval = 2.hours,
  key = "salon-digest",
  systemWriteScope = AsyncWriteScope.ofEntities(MarcelEntity.of[Digest].name)
)(Digest.create(NewDigest("daily digest")).draft)

// --- server queries ---------------------------------------------------------

/** One offered start, as the salon's grid serves it: a derived value with no row behind it, so
  * `world.db` cannot see it and only a query step can.
  */
final case class OpenSlot(slotId: RefTo[Slot], startsAt: Instant) derives MarcelCodec

/** Public, so `Anonymous` must be able to run it. */
final case class OpenSlotsQuery(professionalId: RefTo[Professional]) derives MarcelCodec

object OpenSlotsQuery extends QuerySpec[Any, Unit, OpenSlotsQuery, Unit, List[OpenSlot]]:
  def access: AccessRule[Any, Unit, OpenSlotsQuery, Unit] =
    AccessRule.public[Any, OpenSlotsQuery]

object OpenSlotsHandler
    extends ServerQueryHandler[Any, Unit, SalonCommandPorts, OpenSlotsQuery, Unit, List[
      OpenSlot
    ]](
      OpenSlotsQuery
    ):
  def run(args: OpenSlotsQuery, proof: Unit, ports: SalonCommandPorts)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[OpenSlot]] =
    Right(
      db.view[Slot]
        .where(slot => slot.professionalId == args.professionalId && slot.bookedById.isEmpty)
        .map(slot => OpenSlot(slot.id, slot.startsAt))
    )

/** What the code lookup answers. Carries no ref a scenario could have bound. */
final case class BookingSummary(contactEmail: String, isCancelled: Boolean) derives MarcelCodec

/** Authenticated and code-gated, which gives a `queryExpecting` test both refusal shapes: the
  * anonymous viewer is refused by the access rule (`REQUIRES_LOGIN`), a signed-in one with the
  * wrong code by the query body (`NO_SUCH_BOOKING`).
  */
final case class BookingByCodeQuery(confirmationCode: String) derives MarcelCodec

object BookingByCodeQuery extends QuerySpec[Any, Unit, BookingByCodeQuery, User, BookingSummary]:
  def access: AccessRule[Any, Unit, BookingByCodeQuery, User] =
    AccessRule.authenticated[Any, BookingByCodeQuery]

object BookingByCodeHandler
    extends ServerQueryHandler[
      Any,
      Unit,
      SalonCommandPorts,
      BookingByCodeQuery,
      User,
      BookingSummary
    ](BookingByCodeQuery):
  def run(args: BookingByCodeQuery, proof: User, ports: SalonCommandPorts)(using
      db: TypedDb[Any]
  ): Either[OperationError, BookingSummary] =
    db.view[Booking]
      .all
      .find(_.confirmationCode == args.confirmationCode)
      .toRight(
        OperationError.Form(
          "NO_SUCH_BOOKING",
          TestMessages.text("No booking carries that confirmation code.")
        )
      )
      .map(booking => BookingSummary(booking.contactEmail, booking.cancelledWith.isDefined))

/** The one query whose RESULT is a `RefTo[User]`, so a scenario can bind a user ref through
  * `.query(..., as = ...)` — which must still leave that name unable to act.
  */
final case class WhoAmIQuery(unused: String = "") derives MarcelCodec

object WhoAmIQuery extends QuerySpec[Any, Unit, WhoAmIQuery, User, RefTo[User]]:
  def access: AccessRule[Any, Unit, WhoAmIQuery, User] =
    AccessRule.authenticated[Any, WhoAmIQuery]

object WhoAmIHandler
    extends ServerQueryHandler[Any, Unit, SalonCommandPorts, WhoAmIQuery, User, RefTo[User]](
      WhoAmIQuery
    ):
  def run(args: WhoAmIQuery, proof: User, ports: SalonCommandPorts)(using
      db: TypedDb[Any]
  ): Either[OperationError, RefTo[User]] = Right(proof.id)

/** The read-side twin of [[ExplodeCommand]]: a query body that throws, which the runtime converts
  * into a `QUERY_THREW` rejection.
  */
final case class ExplodeQuery(reason: String) derives MarcelCodec

object ExplodeQuery extends QuerySpec[Any, Unit, ExplodeQuery, User, String]:
  def access: AccessRule[Any, Unit, ExplodeQuery, User] =
    AccessRule.authenticated[Any, ExplodeQuery]

object ExplodeQueryHandler
    extends ServerQueryHandler[Any, Unit, SalonCommandPorts, ExplodeQuery, User, String](
      ExplodeQuery
    ):
  def run(args: ExplodeQuery, proof: User, ports: SalonCommandPorts)(using
      db: TypedDb[Any]
  ): Either[OperationError, String] =
    throw new IllegalStateException(args.reason)

// --- the app --------------------------------------------------------------

/** The salon's schema, the named tuple a generated app writes in `shared/Entities.scala`. The
  * runtime itself is configured with `state = Any`, so this exists only for the reader side:
  * `world.db.slots.all` is the spelling an app's own scenario writes.
  */
type SalonSchema = (
    professionals: Professional,
    services: Service,
    slots: Slot,
    bookings: Booking,
    reminders: Reminder,
    notifications: Notification,
    feedPosts: FeedPost,
    promos: Promo,
    vouchers: Voucher,
    chainLetters: ChainLetter,
    beacons: Beacon,
    flashes: Flash,
    digests: Digest
)

object SalonApp:

  val entities: List[marcel.core.EntityDef[?]] = List(
    MarcelEntity.of[Professional],
    MarcelEntity.of[Service],
    MarcelEntity.of[Slot],
    MarcelEntity.of[Booking],
    MarcelEntity.of[Reminder],
    MarcelEntity.of[Notification],
    MarcelEntity.of[FeedPost],
    MarcelEntity.of[Promo],
    MarcelEntity.of[Voucher],
    MarcelEntity.of[ChainLetter],
    MarcelEntity.of[Beacon],
    MarcelEntity.of[Flash],
    MarcelEntity.of[Digest]
  )

  val handlers: List[CommandHandler[?, Unit, SalonCommandPorts, ?, ?]] = List(
    CreateProfessionalHandler,
    PostToFeedHandler,
    CreateServiceHandler,
    CreateStaffedServiceHandler,
    AssignServiceHandler,
    AssignServicesHandler,
    RemoveProfessionalHandler,
    RemoveSlotHandler,
    RequestReminderHandler,
    RequestNotificationHandler,
    RequestRefusedDeliveryHandler,
    RequestUncertainDeliveryHandler,
    RequestFlakyDeliveryHandler,
    ExplodeHandler,
    OpenWeekHandler,
    BookSlotHandler,
    ReserveBookingHandler,
    RotateConfirmationCodeHandler,
    CancelBookingHandler,
    LaunchPromoHandler,
    IssueVoucherHandler,
    StartChainHandler,
    RenameSalonHandler,
    LightBeaconHandler,
    FileShiftReportHandler
  )

  val temporalRules: TemporalRuleSet[Any] =
    TemporalRules.of[Any](
      slotReminderRule,
      promoExpiryRule,
      voucherExpiryRule,
      chainLetterRule,
      beaconFlashRule
    )

  /** The app as production wires it — Live adapters in both port fields. The simulator replaces
    * them; nothing here knows a scenario exists.
    */
  val options: RuntimeOptions[Unit, SalonCommandPorts, SalonPorts] =
    RuntimeOptions[Unit, SalonCommandPorts, SalonPorts](
      // Overwritten by the simulator with a throwaway temp log.
      dbPath = java.nio.file.Paths.get("scenario-salon-unused.db"),
      entities = entities,
      appPublicUrl = AppPublicUrl.forScenarios,
      commandPorts = CommandPortRegistry(SalonCommandPorts()),
      ports = SalonPorts(),
      readPolicy = ReadPolicy.denyAll,
      authContextEncoder = io.circe.Encoder.encodeUnit,
      handlers = handlers,
      queries = List(OpenSlotsHandler, BookingByCodeHandler, WhoAmIHandler, ExplodeQueryHandler),
      effectHandlers = List(
        SlotReminderHandler,
        SlotNotificationHandler,
        VoucherExpiryHandler,
        RefusedDeliveryHandler,
        UncertainDeliveryHandler,
        FlakyDeliveryHandler
      ),
      temporalRules = temporalRules
    )

  /** [[options]] plus the digest cron. A separate value, not part of the shared one: a boot-armed
    * cron fires for EVERY scenario that advances past its interval, which would change the
    * fired-job traces of every other suite.
    */
  val optionsWithDigestCron: RuntimeOptions[Unit, SalonCommandPorts, SalonPorts] =
    options.copy(crons = List(digestCron))

  /** [[options]] with a REAL read policy, for `world.viewedBy(...)`. One entity per verdict shape
    * so a visibility assertion has both directions to compare:
    *
    *   - `Professional` — public: everyone, the anonymous viewer included.
    *   - `Service` — authenticated: any registered viewer, never the anonymous one.
    *   - `Slot` — the client who booked it, and nobody else (not even the salon owner who opened
    *     the week).
    *   - `Reminder` — hidden from every viewer, while the omniscient `World` still sees it.
    *   - everything else — unlisted, and `unsafePartial` is fail-CLOSED, so also hidden.
    *
    * Separate from [[options]] on purpose: the `denyAll` default there is itself a case worth
    * asserting (an app that shows its viewers nothing at all).
    */
  val optionsWithReadRules: RuntimeOptions[Unit, SalonCommandPorts, SalonPorts] =
    options.copy(readPolicy = SalonReadPolicy)

  /** The fakes every salon scenario installs for the app's OWN ports. The framework's own (`Clock`,
    * `Random`, `EmailSender`) come from the simulator.
    */
  val portFakes = PortFakes.forApp(SalonPorts()).withPort[SalonNotifier](new FakeSalonNotifier)

  /** A scenario bound to this app — where every suite below starts. Deliberately unannotated: the
    * inferred type carries which fake stands in for which port, which is what `world.ports` reads.
    */
  def scenario = Scenario.ofOptions[SalonSchema](options, portFakes)

  /** One type parameter instead of five, for every fragment below — the fixture's stand-in for the
    * `AppScenario[Env]` alias a generated app declares beside its spec.
    */
  type SalonScenario[Env] =
    Scenario[SalonSchema, SalonCommandPorts, SalonPorts, portFakes.Fakes, Env]

  /** [[scenario]] against the options that carry a real read policy — what `world.viewedBy` needs.
    * A second builder rather than a second run call: the app is fixed when the scenario is built.
    */
  def scenarioWithReadRules = Scenario.ofOptions[SalonSchema](optionsWithReadRules, portFakes)

  def scenarioWithDigestCron = Scenario.ofOptions[SalonSchema](optionsWithDigestCron, portFakes)

  /** [[scenario]] with NO fake for the app's own port — what proves the simulator refuses to run a
    * port against its Live adapter.
    */
  def scenarioWithoutAppFakes = Scenario.ofOptions[SalonSchema](options)

/** The salon's read rules, for the scenarios that assert on `world.viewedBy(...)`.
  * `ReadRules.unsafePartial` rather than `ReadRules.exhaustive`: the exhaustiveness macro reads an
  * app's `Schema` mirror and this fixture's state type is `Any` — this is the escape hatch that
  * constructor's own scaladoc reserves for framework test fixtures.
  */
object SalonReadPolicy extends ReadPolicy[Any]:
  type AuthContext = Unit

  def buildAuthContext(actor: Option[User])(using db: TypedDb[Any]): Unit = ()

  /** `unsafeOpaque` rather than `ReadRule.sameUser`: the booker is an OPTIONAL ref (an unbooked
    * slot belongs to nobody), which `sameUser`'s required-ref shape cannot express. Nothing beyond
    * the slot's own row is read, hence `Invalidation.selfRowOnly`.
    */
  private val bookedByTheViewer: ReadRule[Any, Unit, Slot] =
    ReadRule.unsafeOpaque[Any, Unit, Slot](
      Invalidation.selfRowOnly,
      dependsOnAuthContext = false
    )((slot, ctx) => ctx.actor.exists(viewer => slot.bookedById.contains(viewer.id)))

  def rules: ReadRules[Any, Unit] =
    ReadRules.unsafePartial[Any, Unit](
      ReadRuleEntry.of[Any, Unit, Professional](ReadRule.public),
      ReadRuleEntry.of[Any, Unit, Service](ReadRule.authenticated),
      ReadRuleEntry.of[Any, Unit, Slot](bookedByTheViewer),
      ReadRuleEntry.of[Any, Unit, Reminder](ReadRule.hidden),
      ReadRuleEntry.of[Any, Unit, FeedPost](ReadRule.public)
    )

/** The shared shape of every end-to-end simulator suite: run the scenario against the salon app and
  * unwrap the side of the answer the test is about. Failing on the WRONG side prints the error's
  * own rendered message, so a broken scenario reads like a scenario failure, not like an unmatched
  * `Either`.
  */
trait SalonScenarioSuite extends munit.CatsEffectSuite:

  val t0: Instant = Instant.parse("2026-01-01T09:00:00Z")

  def run(
      scenario: Scenario[?, ?, ?, ?, ?],
      jobTickBudget: Int = MarcelSimulator.JobTickBudget
  ): IO[Either[SimulatorError, Trace]] =
    scenario.runOutcomeWithJobTickBudget(jobTickBudget)

  def failureOf(
      scenario: Scenario[?, ?, ?, ?, ?],
      jobTickBudget: Int = MarcelSimulator.JobTickBudget
  ): IO[SimulatorError] =
    run(scenario, jobTickBudget).map(_.swap.getOrElse(fail("expected the scenario to be refused")))

  def traceOf(
      scenario: Scenario[?, ?, ?, ?, ?],
      jobTickBudget: Int = MarcelSimulator.JobTickBudget
  ): IO[Trace] =
    run(scenario, jobTickBudget).map(
      _.fold(error => fail(s"expected the scenario to pass, but:\n${error.message}"), identity)
    )

  /** What the pipeline ASKED a destination for, read off the `EffectRequested` events the fired
    * jobs produced. This is the scenario-level question about a send: the effect was requested for
    * this recipient and executed. What the message says is the handler's business, unit-tested by
    * calling the handler with a fake port.
    */
  def requestedRecipients(trace: Trace, effectType: String, field: String): List[String] =
    trace.requestedEffects
      .filter(_.effectType == effectType)
      .flatMap(_.payload.hcursor.get[String](field).toOption)

  def reminderRecipients(trace: Trace): List[String] =
    requestedRecipients(trace, "SlotReminderRequested", "contactEmail")

  /** The salon everything else builds on: two registered people, a professional, a service, the
    * service assigned to the professional through `ref(...)`, and one open slot.
    */
  /** The seeding steps as a fragment, so a suite that needs a DIFFERENT options value can lay them
    * over its own starting scenario — the app is fixed when the scenario is built.
    */
  def seedSalon(start: SalonApp.SalonScenario[Any]) = start
    .startingAt(t0)
    .register("dono@x.com", as = "owner")
    .register("cliente@x.com", as = "cliente")
    .command("owner", CreateProfessionalCommand("Ana"), creates = "ana".as[Professional])
    .command("owner", CreateServiceCommand("Corte", 30), creates = "corte".as[Service])
    .command("owner", AssignServiceCommand(ref("ana"), ref("corte")))
    .command("owner", OpenWeekCommand(ref("ana"), 1), creates = "slot".as[Slot])

  def seededSalon = seedSalon(SalonApp.scenario)
