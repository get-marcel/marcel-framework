package marcel.cli.inspection.readers

import marcel.cli.apicard.*
import marcel.cli.commands.AppDescribeCommand
import marcel.cli.compile.*
import marcel.cli.contract.model.*
import marcel.cli.inspection.*
import marcel.cli.inspection.inventory.*
import marcel.cli.inspection.tasty.*
import marcel.cli.report.*

import munit.FunSuite

/** Covers `app describe` extraction from a compiled workspace. */
class ApiCardReaderSpec extends FunSuite:

  private val specStub =
    """package marcel

package core {
trait CommandSpec[-S, -AuthContext, A, +P]:
  def name: CommandName =
    val raw = this.getClass.getSimpleName
    CommandName(if raw.endsWith("$") then raw.dropRight(1) else raw)
}

package read {
import marcel.core.*

trait QuerySpec[-S, -AuthContext, A, +P, R]:
  def name: QueryName =
    val raw = this.getClass.getSimpleName
    QueryName(if raw.endsWith("$") then raw.dropRight(1) else raw)

final class TypedDb[+S](val tag: String)
}
"""

  private val idsStub =
    """package marcel

package core {
opaque type CommandName = String
object CommandName:
  def apply(s: String): CommandName = s

opaque type QueryName = String
object QueryName:
  def apply(s: String): QueryName = s
}
"""

  private val errorStub =
    """package marcel

package i18n {
final case class Message(text: String)
}

package core {
import marcel.i18n.*

sealed trait OperationError

object OperationError:
  final case class Field(field: String, code: String, message: Message, detail: Option[String] = None)
      extends OperationError

  object Field:
    def apply(field: String, code: String, message: String): Field =
      Field(field, code, Message(message))

  final case class Form(code: String, message: Message, detail: Option[String] = None)
      extends OperationError

  final case class Reference(entity: String, ref: String, code: String, message: Message)
      extends OperationError

  final case class Permission(code: String, message: Message) extends OperationError

  final case class Conflict(field: Option[String], code: String, message: Message)
      extends OperationError
}
"""

  private val ruleStub =
    """package marcel

package rules {
trait InvariantEntry[A]:
  def code(code: String): InvariantEntry[A] = this
}
"""

  private val effectStub =
    """package marcel

package effects {
trait EffectRequested[Err]

enum EffectDeliveryMode:
  case ProviderIdempotent, AtMostOnce

final class EffectRequestedMeta[E <: EffectRequested[?]](
    val effectType: String,
    val deliveryMode: EffectDeliveryMode
)

object EffectRequested:
  def captured[E <: EffectRequested[?]](deliveryMode: EffectDeliveryMode): EffectRequestedMeta[E] =
    new EffectRequestedMeta[E]("", deliveryMode)
  def materialized[E <: EffectRequested[?], Prepared](
      deliveryMode: EffectDeliveryMode,
      preparedVersion: Int = 1
  ): EffectRequestedMeta[E] = new EffectRequestedMeta[E]("", deliveryMode)
}
"""

  private val handlerStub =
    """package marcel

package handlers {
trait CommandHandler[S, AuthContext, Ports, A, P]
trait ServerQueryHandler[S, AuthContext, Ports, A, P, R]
}
"""

  private val entityMetadataStub =
    """package marcel

package entity {
import scala.annotation.StaticAnnotation

final class uniqueKeys(keys: String*) extends StaticAnnotation
final class uniqueKeysNormalized(keys: String*) extends StaticAnnotation
final class ownedBy(field: String) extends StaticAnnotation
final class unbounded extends StaticAnnotation
}
"""

  private val appSource =
    """package app

import marcel.core.*
import marcel.effects.*
import marcel.entity.*
import marcel.i18n.*
import marcel.policy.*
import marcel.read.*
import marcel.values.*

import java.time.Instant

case class Service(id: RefTo[Service], createdAt: Instant, updatedAt: Instant, name: NonEmptyString)
    extends Entity[Service]

@ownedBy("customerId")
@uniqueKeys("serviceId", "startAt")
case class Booking(
    id: RefTo[Booking],
    createdAt: Instant,
    updatedAt: Instant,
    customerId: NonEmptyString,
    serviceId: RefTo[Service],
    startAt: Instant
) extends Entity[Booking]

// Declared but deliberately NOT in the Schema below — an entity the runtime has no projection for.
case class ScratchNote(id: RefTo[ScratchNote], createdAt: Instant, updatedAt: Instant, text: NonEmptyString)
    extends Entity[ScratchNote]

case class Schema(services: Service, bookings: Booking)

object RuleErrors:
  inline val CancelWindowClosed = "CANCEL_WINDOW_CLOSED"
  inline val ServiceFull = "SERVICE_FULL"

object Limits:
  val capacity = new marcel.rules.InvariantEntry[Booking] {}.code(RuleErrors.ServiceFull)

object Errors:
  val slotTaken = OperationError.Conflict(Some("startAt"), "SLOT_TAKEN", Message("taken"))
  val slotLocked = new OperationError.Conflict(None, "SLOT_LOCKED", Message("locked"))
  val slotRebooked = slotTaken.copy(code = "SLOT_REBOOKED")
  val cancelWindowClosed = OperationError.Form(RuleErrors.CancelWindowClosed, Message("too late"))
  val prefixed = OperationError.Form(NameSuffix.value + "_TAKEN", Message("taken"))
  def bookingNotFound(ref: String) =
    OperationError.Reference("booking", ref, "BOOKING_NOT_FOUND", Message("missing"))

case class CreateBookingCommand(serviceId: RefTo[Service], startAt: Instant)
object CreateBookingCommand extends CommandSpec[Schema, Any, CreateBookingCommand, Any]:
  def access = AccessRule.authenticated[Schema, CreateBookingCommand]
  // The `CopyText` overload — a different `apply` whose `code` sits at the same NAME.
  def validate(args: CreateBookingCommand): List[OperationError] =
    List(OperationError.Field("startAt", "SLOT_IN_PAST", "in the past"))

// The object's name is the wire name, never the args type's.
case class LookupAppointmentArgs(bookingId: RefTo[Booking])
case class LookupAppointmentResult(found: Boolean, startAt: Option[Instant])
object LookupAppointmentQuery
    extends QuerySpec[Schema, Any, LookupAppointmentArgs, Any, LookupAppointmentResult]:
  def access = AccessRule.public[Schema, LookupAppointmentArgs]

// A spec that overrides `name`: the framework's derivation does NOT decide its wire name.
case class RenameServiceCommand(serviceId: RefTo[Service], name: NonEmptyString)
object RenameServiceCommand extends CommandSpec[Schema, Any, RenameServiceCommand, Any]:
  override def name: CommandName = CommandName("rename-service")
  def access = AccessRule.authenticated[Schema, RenameServiceCommand]

// An override the compiler does not fold to a literal — the card must refuse to guess it.
case class ArchiveServiceCommand(serviceId: RefTo[Service])
object ArchiveServiceCommand extends CommandSpec[Schema, Any, ArchiveServiceCommand, Any]:
  override def name: CommandName = CommandName("archive-" + NameSuffix.value)
  def access = AccessRule.authenticated[Schema, ArchiveServiceCommand]

object NameSuffix:
  val value: String = "service"

object SpecNames:
  def isVerbose: Boolean = true
  transparent inline def fixed(@scala.annotation.unused ignored: Unit): CommandName =
    CommandName("toggle-service")

case class ToggleServiceCommand(serviceId: RefTo[Service])
object ToggleServiceCommand extends CommandSpec[Schema, Any, ToggleServiceCommand, Any]:
  override def name: CommandName =
    SpecNames.fixed(if SpecNames.isVerbose then println("on") else ())
  def access = AccessRule.authenticated[Schema, ToggleServiceCommand]

case class BookingEmailRequested(bookingId: RefTo[Booking], to: NonEmptyString, sentAt: Instant)
    extends EffectRequested[Nothing]

given EffectRequestedMeta[BookingEmailRequested] =
  EffectRequested.captured[BookingEmailRequested](EffectDeliveryMode.ProviderIdempotent)

case class LedgerSyncRequested(bookingId: RefTo[Booking]) extends EffectRequested[Nothing]

given EffectRequestedMeta[LedgerSyncRequested] =
  EffectRequested.materialized[LedgerSyncRequested, String](EffectDeliveryMode.AtMostOnce)

case class ImportedModeRequested(bookingId: RefTo[Booking]) extends EffectRequested[Nothing]

given EffectRequestedMeta[ImportedModeRequested] =
  import EffectDeliveryMode.*
  EffectRequested.captured[ImportedModeRequested](AtMostOnce)

case class PreparedLocalRequested(bookingId: RefTo[Booking]) extends EffectRequested[Nothing]

given EffectRequestedMeta[PreparedLocalRequested] =
  val version = 2
  EffectRequested.materialized[PreparedLocalRequested, String](
    EffectDeliveryMode.ProviderIdempotent,
    preparedVersion = version
  )

// No `EffectRequestedMeta` at all — the effect exists, its delivery cannot be read.
case class OrphanEffectRequested(bookingId: RefTo[Booking]) extends EffectRequested[Nothing]
"""

  private val handlerSource =
    """package app

import marcel.core.*
import marcel.handlers.*
import marcel.i18n.*
import marcel.read.*

abstract class AppHandler[A](spec: CommandSpec[Schema, Any, A, Any])
    extends CommandHandler[Schema, Any, Any, A, Any]

abstract class AppQueryHandler[A, R](spec: QuerySpec[Schema, Any, A, Any, R])
    extends ServerQueryHandler[Schema, Any, Any, A, Any, R]

object CreateBookingHandler extends AppHandler[CreateBookingCommand](CreateBookingCommand):
  // Declared in the HANDLER, not the spec — the card attributes it to the same command.
  val outsideHours = OperationError.Field("startAt", "SLOT_OUTSIDE_HOURS", Message("closed"))

object LookupAppointmentHandler
    extends AppQueryHandler[LookupAppointmentArgs, LookupAppointmentResult](LookupAppointmentQuery)

object AppMain:
  val handlers = List(CreateBookingHandler)
  val queries = List(LookupAppointmentHandler)
"""

  private lazy val card: ApiCard =
    val root = AppWorkspace.fixture("marcel-api-card-surface", Platform.Jvm)(
      "shared/access.scala" -> AppWorkspace.accessStub,
      "shared/domainPrimitives.scala" -> AppWorkspace.primitivesStub,
      "shared/entityMetadata.scala" -> entityMetadataStub,
      "shared/ids.scala" -> idsStub,
      "shared/specs.scala" -> specStub,
      "shared/errors.scala" -> errorStub,
      "shared/rules.scala" -> ruleStub,
      "shared/effects.scala" -> effectStub,
      "jvm/handlersBase.scala" -> handlerStub,
      "shared/App.scala" -> appSource,
      "jvm/Handlers.scala" -> handlerSource
    )
    AppDescribeCommand
      .run(root)
      .fold(report => fail(report.renderHuman(ReportSubject.ApiCard)), identity)

  private def query(ref: String): CardQuery =
    card.queries.find(_.specRef == ref).getOrElse(fail(s"query $ref missing"))

  private def command(ref: String): CardCommand =
    card.commands.find(_.specRef == ref).getOrElse(fail(s"command $ref missing"))

  test("a query's wire name is the spec OBJECT's name, not its args type's") {
    assertEquals(
      query("LookupAppointmentQuery").wireName,
      SpecWireName.Known("LookupAppointmentQuery", WireNameOrigin.Derived)
    )
    assertEquals(query("LookupAppointmentQuery").argumentsRef, "LookupAppointmentArgs")
  }

  test("a command's wire name keeps its `Command` suffix") {
    assertEquals(
      command("CreateBookingCommand").wireName,
      SpecWireName.Known("CreateBookingCommand", WireNameOrigin.Derived)
    )
  }

  test("payload and result shapes come from the spec's own type arguments") {
    assertEquals(
      query("LookupAppointmentQuery").arguments,
      List(ActualField("bookingId", "RefTo[Booking]", "marcel.core.RefTo[Booking]"))
    )
    assertEquals(query("LookupAppointmentQuery").resultType, Some("LookupAppointmentResult"))
    assertEquals(
      command("CreateBookingCommand").arguments,
      List(
        ActualField("serviceId", "RefTo[Service]", "marcel.core.RefTo[Service]"),
        ActualField("startAt", "Instant", "java.time.Instant")
      )
    )
    // The result's own shape is on the card as a payload type.
    assertEquals(
      card.products.find(_.ref == "LookupAppointmentResult").map(_.fields),
      Some(
        List(
          ActualField("found", "Boolean", "Boolean"),
          ActualField("startAt", "Option[Instant]", "Option[java.time.Instant]")
        )
      )
    )
  }

  test("a spec overriding `name` with a literal reports the literal") {
    assertEquals(
      command("RenameServiceCommand").wireName,
      SpecWireName.Known("rename-service", WireNameOrigin.Declared)
    )
  }

  test("a transparent helper's literal is read past a branching argument it ignores") {
    assertEquals(
      command("ToggleServiceCommand").wireName,
      SpecWireName.Known("toggle-service", WireNameOrigin.Declared)
    )
  }

  test("a `name` override that is not a literal is reported unknown, never guessed") {
    assertEquals(
      command("ArchiveServiceCommand").wireName,
      SpecWireName.Uninspectable("ArchiveServiceCommand")
    )
  }

  test("error codes are read from both OperationError overloads and both declaration sites") {
    // `SLOT_IN_PAST` comes from the spec's `validate` through the CopyText overload;
    // `SLOT_OUTSIDE_HOURS` from the handler through the generated one.
    assertEquals(
      command("CreateBookingCommand").errorCodes.map(_.code),
      List("SLOT_IN_PAST", "SLOT_OUTSIDE_HOURS")
    )
    // The app-wide catalog carries every literal code, whoever declared it.
    val catalog = card.errorCatalog.map(_.code)
    assert(catalog.contains("SLOT_TAKEN"), catalog.toString)
    assert(catalog.contains("BOOKING_NOT_FOUND"), catalog.toString)
    assert(catalog.contains("SLOT_IN_PAST"), catalog.toString)
    assert(catalog.contains("SLOT_OUTSIDE_HOURS"), catalog.toString)
  }

  test("a code given to an OperationError copy reaches the catalog") {
    val catalog = card.errorCatalog.map(_.code)
    assert(catalog.contains("SLOT_REBOOKED"), catalog.toString)
  }

  test("a code referenced through a scaffolder-owned RuleErrors val still reaches the catalog") {
    val catalog = card.errorCatalog.map(_.code)
    assert(catalog.contains("CANCEL_WINDOW_CLOSED"), catalog.toString)
  }

  test("a computed code is not read as the literal it is built from") {
    val catalog = card.errorCatalog.map(_.code)
    assert(!catalog.contains("_TAKEN"), catalog.toString)
  }

  test("each error code carries the OperationError member that refuses with it") {
    val byCode = card.errorCatalog.map(entry => entry.code -> entry.variant).toMap
    assertEquals(byCode.get("SLOT_TAKEN"), Some(OperationErrorVariant.Conflict))
    assertEquals(byCode.get("SLOT_LOCKED"), Some(OperationErrorVariant.Conflict))
    assertEquals(byCode.get("BOOKING_NOT_FOUND"), Some(OperationErrorVariant.Reference))
    assertEquals(byCode.get("SLOT_IN_PAST"), Some(OperationErrorVariant.Field))
    assertEquals(byCode.get("SERVICE_FULL"), Some(OperationErrorVariant.Conflict))
  }

  test("the shared Errors catalog is not attributed to any one command") {
    // Every command can reach `Errors.slotTaken`; saying one of them raises it would be a guess.
    assert(!command("CreateBookingCommand").errorCodes.exists(_.code == "SLOT_TAKEN"))
    assertEquals(
      card.errorCatalog.find(_.code == "SLOT_TAKEN").flatMap(_.owner),
      Some("Errors")
    )
  }

  test("effect payload fields are read off the case class") {
    val effect = card.effects.find(_.ref == "BookingEmailRequested").getOrElse(fail("missing"))
    assertEquals(
      effect.fields,
      List(
        ActualField("bookingId", "RefTo[Booking]", "marcel.core.RefTo[Booking]"),
        ActualField("to", "NonEmptyString", "marcel.values.NonEmptyString"),
        ActualField("sentAt", "Instant", "java.time.Instant")
      )
    )
  }

  test("effect delivery is read from the EffectRequestedMeta declaration next to it") {
    def delivery(ref: String): EffectDeliveryDeclaration =
      card.effects.find(_.ref == ref).getOrElse(fail(s"effect $ref missing")).delivery

    assertEquals(
      delivery("BookingEmailRequested"),
      EffectDeliveryDeclaration.Captured(EffectDelivery.ProviderIdempotent)
    )
    assertEquals(
      delivery("LedgerSyncRequested"),
      EffectDeliveryDeclaration.Materialized(EffectDelivery.AtMostOnce)
    )
    // Statements before the call (an import, a local val) do not hide it.
    assertEquals(
      delivery("ImportedModeRequested"),
      EffectDeliveryDeclaration.Captured(EffectDelivery.AtMostOnce)
    )
    assertEquals(
      delivery("PreparedLocalRequested"),
      EffectDeliveryDeclaration.Materialized(EffectDelivery.ProviderIdempotent)
    )
    // No meta declaration: the effect is still listed, its delivery is not invented.
    assertEquals(delivery("OrphanEffectRequested"), EffectDeliveryDeclaration.Undeclared)
  }

  test("entity fields, metadata and schema membership are on the card") {
    val booking = card.entities.find(_.ref == "Booking").getOrElse(fail("Booking missing"))
    assert(booking.isInSchema)
    assertEquals(booking.ownership, Some("customerId"))
    assertEquals(booking.unique.map(_.fields), List(List("serviceId", "startAt")))
    assertEquals(
      booking.fields.map(_.name),
      // `id`/`createdAt`/`updatedAt` are framework-owned and never part of the app surface.
      List("customerId", "serviceId", "startAt")
    )
    assertEquals(
      booking.fields.find(_.name == "serviceId").map(_.scalaType),
      Some("RefTo[Service]")
    )
    // Declared, but the runtime has no projection for it.
    assert(!card.entities.find(_.ref == "ScratchNote").exists(_.isInSchema))
  }

  test("handler registration is read from AppMain") {
    assert(command("CreateBookingCommand").isHandlerRegistered)
    assert(query("LookupAppointmentQuery").isHandlerRegistered)
    // Declared with no handler at all: the runtime cannot dispatch it.
    assert(!command("RenameServiceCommand").isHandlerRegistered)
  }

  test("declared access reaches the card") {
    assertEquals(
      command("CreateBookingCommand").access,
      SpecAccess.Declared(ActualAccess.Authenticated)
    )
    assertEquals(query("LookupAppointmentQuery").access, SpecAccess.Declared(ActualAccess.Public))
  }

  test("the rendered card shows the real dispatch name for the mismatched query") {
    val text = card.renderHuman
    assert(text.contains("LookupAppointmentQuery"), text)
    assert(text.contains("args type: LookupAppointmentArgs"), text)
    // The wrong name the hand-built card recorded must appear nowhere as a wire name.
    assert(!text.linesIterator.exists(_.trim == "LookupAppointment"), text)
  }
