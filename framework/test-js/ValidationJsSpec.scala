package marcel.test

import java.time.Instant

import marcel.i18n.Locale

import io.circe.Json
import io.circe.parser.decode
import io.circe.syntax.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.forms.*
import marcel.policy.*
import marcel.read.*
import marcel.schema.*
import marcel.values.*
import marcel.page.*
import marcel.i18n.{FrameworkCopy, Message}
import marcel.ui.*
import marcel.effects.Clock
import munit.FunSuite
import tyrian.*
import marcel.i18n.TestMessages

class ValidationJsSpec extends FunSuite:

  private def commandReqId[S, AuthContext](
      effect: PageEffect[Nothing, S, AuthContext]
  ): ClientReqId =
    effect match
      case PageEffect.Command(_, _, Some(reqId)) => reqId
      case other => fail(s"expected PageEffect.Command with reqId, got: $other")

  private def testUser(id: RefTo[User]): User =
    User(
      id = id,
      createdAt = Instant.EPOCH,
      updatedAt = Instant.EPOCH,
      email = Email.unsafe(s"${id.value}@example.com"),
      isActive = true,
      scopes = PermissionScopes.empty
    )

  final case class Guest(
      id: RefTo[Guest],
      createdAt: Instant,
      updatedAt: Instant,
      email: Email,
      partySize: PositiveInt
  ) extends Entity[Guest] derives MarcelCodec, MarcelEntity

  final case class Wedding(
      id: RefTo[Wedding],
      createdAt: Instant,
      updatedAt: Instant,
      name: NonEmptyString
  ) extends Entity[Wedding] derives MarcelCodec, MarcelEntity

  final case class AddGuest(
      weddingId: RefTo[Wedding],
      email: Email,
      partySize: PositiveInt,
      notes: Option[String]
  ) derives MarcelCodec

  enum Rsvp derives EnumCodec:
    case Yes, No, Maybe

  final case class SetRsvp(
      weddingId: RefTo[Wedding],
      rsvp: Rsvp
  ) derives MarcelCodec

  object AddGuestCommand extends CommandSpec[Any, Unit, AddGuest, Unit]:
    def access: AccessRule[Any, Unit, AddGuest, Unit] = AccessRule.public[Any, AddGuest]
    def validate(args: AddGuest, db: TypedDb[Any], clock: Clock): List[OperationError] =
      Nil
    def optimisticHint(args: AddGuest, db: TypedDb[Any]): List[EventDraft] =
      Nil

  object AuthenticatedAddGuestCommand extends CommandSpec[Any, Unit, AddGuest, User]:
    def access: AccessRule[Any, Unit, AddGuest, User] = AccessRule.authenticated[Any, AddGuest]
    def validate(args: AddGuest, db: TypedDb[Any], clock: Clock): List[OperationError] =
      Nil
    def optimisticHint(args: AddGuest, db: TypedDb[Any]): List[EventDraft] =
      Nil

  test("FieldConstraint.validate runs on Scala.js for client-side form checks"):
    val errors = FieldConstraint.validate(
      field = "email",
      value = Json.fromString("not-email"),
      constraints = List(FieldConstraint.NonBlank, FieldConstraint.Email)
    )

    assertEquals(errors.map(_.code.value), List("INVALID_EMAIL"))

  test("FieldConstraint.validate preserves params for parameterized constraints"):
    val errors = FieldConstraint.validate(
      field = "name",
      value = Json.fromString("Al"),
      constraints = List(FieldConstraint.MinLength(3))
    )

    errors match
      case List(ValidationError.Field("name", ValidationCode.MinLength, message)) =>
        assertEquals(
          message,
          Message(FrameworkCopy.minLength, "min" -> 3)
        )
      case other => fail(s"expected MIN_LENGTH field error, got: $other")

  test("SchemaDoc decodes field constraints on Scala.js as typed values"):
    val schema = SchemaDoc(
      entities = List(
        SchemaEntityDoc(
          name = EntityName("guest"),
          version = Version(1),
          fields = Map(
            "email" -> FieldDef.Str(required = true),
            "partySize" -> FieldDef.Num(required = true, kind = NumberKind.Integer)
          ),
          fieldConstraints = Map(
            "email" -> List(FieldConstraint.Email),
            "partySize" -> List(FieldConstraint.Positive)
          )
        )
      ),
      commands = List(SchemaCommandDoc("add_guest")),
      secrets = Nil
    )

    val decoded = decode[SchemaDoc](schema.asJson.noSpaces)

    decoded match
      case Right(doc) =>
        val guest = doc.entities.head
        assertEquals(guest.fieldConstraints("email"), List(FieldConstraint.Email))
        assertEquals(
          FieldConstraint
            .validate(
              field = "partySize",
              value = Json.fromInt(0),
              constraints = guest.fieldConstraints("partySize")
            )
            .map(_.code.value),
          List("MUST_BE_POSITIVE")
        )
      case Left(err) => fail(s"expected schema doc to decode on Scala.js, got: $err")

  test("SchemaForm exposes typed field metadata for UI rendering"):
    val schema = SchemaDoc(
      entities = List(
        SchemaEntityDoc(
          name = EntityName("guest"),
          version = Version(1),
          fields = Map(
            "email" -> FieldDef.Str(required = true),
            "partySize" -> FieldDef.Num(required = true, kind = NumberKind.Integer),
            "status" -> FieldDef.Enum(
              required = true,
              enumName = EnumName("InviteStatus"),
              values = List("Invited", "Confirmed")
            ),
            "weddingId" -> FieldDef.Ref(required = true, entity = EntityName("wedding"))
          ),
          fieldConstraints = Map(
            "email" -> List(FieldConstraint.Email),
            "partySize" -> List(FieldConstraint.Positive)
          )
        )
      ),
      commands = Nil,
      secrets = Nil
    )

    val form = SchemaForm.required(schema, EntityName("guest"))

    assertEquals(form.field("email").map(_.inputKind), Some(FormInputKind.Text))
    assertEquals(form.field("email").map(_.constraints), Some(List(FieldConstraint.Email)))
    assertEquals(form.field("partySize").map(_.inputKind), Some(FormInputKind.Number))
    assertEquals(form.field("status").map(_.inputKind), Some(FormInputKind.Select))
    assertEquals(form.field("weddingId").flatMap(_.refEntity), Some(EntityName("wedding")))

  test("SchemaForm validates and coerces raw form values"):
    val schema = SchemaDoc(
      entities = List(
        SchemaEntityDoc(
          name = EntityName("guest"),
          version = Version(1),
          fields = Map(
            "name" -> FieldDef.Str(required = true),
            "email" -> FieldDef.Str(required = true),
            "partySize" -> FieldDef.Num(required = true, kind = NumberKind.Integer)
          ),
          fieldConstraints = Map(
            "name" -> List(FieldConstraint.NonBlank),
            "email" -> List(FieldConstraint.Email),
            "partySize" -> List(FieldConstraint.Positive)
          )
        )
      ),
      commands = Nil,
      secrets = Nil
    )

    val form = SchemaForm.required(schema, EntityName("guest"))

    val invalid = form.coerce(
      Map(
        "name" -> "   ",
        "email" -> "not-email",
        "partySize" -> "0"
      ),
      Locale.En
    )

    // The blank name is REQUIRED_FIELD_MISSING, not MUST_BE_NON_EMPTY: `coerce` trims first, so a
    // whitespace-only required field reads as unfilled — the constraint behind it never gets a
    // value to judge.
    assertEquals(
      invalid.left.toOption.get.map(_.code.value),
      List("INVALID_EMAIL", "REQUIRED_FIELD_MISSING", "MUST_BE_POSITIVE")
    )

    val valid = form.coerce(
      Map(
        "name" -> " Ada ",
        "email" -> " ADA@EXAMPLE.COM ",
        "partySize" -> "3"
      ),
      Locale.En
    )

    assertEquals(
      valid,
      Right(
        Map(
          "name" -> Json.fromString("Ada"),
          "email" -> Json.fromString("ada@example.com"),
          "partySize" -> Json.fromDoubleOrNull(3.0)
        )
      )
    )

  test("SchemaForm coerce mirrors writer sanity checks for DateOnly/DateTime/Money"):
    val schema = SchemaDoc(
      entities = List(
        SchemaEntityDoc(
          name = EntityName("booking"),
          version = Version(1),
          fields = Map(
            "day" -> FieldDef.DateOnly(required = true),
            "startsAt" -> FieldDef.DateTime(required = true),
            "price" -> FieldDef.Money(required = true, currency = "BRL")
          )
        )
      ),
      commands = Nil,
      secrets = Nil
    )

    val form = SchemaForm.required(schema, EntityName("booking"))
    def coerceField(field: String, raw: String): Either[List[ValidationError], Json] =
      form.field(field).getOrElse(fail(s"missing field $field")).coerce(raw, Locale.En)

    // DateOnly: regex-shaped garbage and impossible calendar dates are rejected client-side too.
    assert(coerceField("day", "2026-99-99").isLeft)
    assert(coerceField("day", "2026-02-30").isLeft)
    assert(coerceField("day", "2023-02-29").isLeft)
    assert(coerceField("day", "not-a-date").isLeft)
    assertEquals(coerceField("day", "2024-02-29"), Right(Json.fromString("2024-02-29")))

    assert(coerceField("startsAt", "1714000000000").isLeft)
    assert(coerceField("startsAt", "2300-01-01T10:00").isLeft)
    assertEquals(
      coerceField("startsAt", "2024-04-24T20:06:40"),
      Right(Json.fromLong(1714000000000L))
    )

    assert(coerceField("price", "1000000000000001").isLeft)
    assertEquals(coerceField("price", "19.99"), Right(Json.fromLong(1999L)))

  test("SchemaForm reports missing required and unknown fields"):
    val schema = SchemaDoc(
      entities = List(
        SchemaEntityDoc(
          name = EntityName("guest"),
          version = Version(1),
          fields = Map(
            "name" -> FieldDef.Str(required = true),
            "notes" -> FieldDef.Str(required = false)
          )
        )
      ),
      commands = Nil,
      secrets = Nil
    )

    val form = SchemaForm.required(schema, EntityName("guest"))
    val errors = form.coerce(Map("extra" -> "wat"), Locale.En).left.toOption.get

    assertEquals(
      errors.map {
        case ValidationError.Field(field, code, _) => field -> code.value
        case other => fail(s"expected field error, got: $other")
      },
      List("extra" -> "UNKNOWN_FIELD", "name" -> "REQUIRED_FIELD_MISSING")
    )

  test("FormSchema builds a local typed form without /__marcel/schema"):
    val form = FormSchema[Guest]

    assertEquals(form.entity.name, summon[EntityDef[Guest]].name)
    assertEquals(form.field("email").map(_.constraints), Some(List(FieldConstraint.Email)))
    assertEquals(form.field("partySize").map(_.constraints), Some(List(FieldConstraint.Positive)))

  test("FormSchema derives typed command args forms from case class fields"):
    val form = FormSchema[AddGuest]

    assertEquals(form.field("weddingId").flatMap(_.refEntity), Some(EntityName("wedding")))
    assertEquals(form.field("email").map(_.constraints), Some(List(FieldConstraint.Email)))
    assertEquals(form.field("partySize").map(_.constraints), Some(List(FieldConstraint.Positive)))
    assertEquals(form.field("notes").map(_.required), Some(false))

    val parsed = summon[FormSchema[AddGuest]].parse(
      Map(
        "weddingId" -> "w1",
        "email" -> " ADA@EXAMPLE.COM ",
        "partySize" -> "3"
      ),
      Locale.En
    )

    parsed match
      case Right(args) =>
        assertEquals(args.weddingId, RefTo[Wedding]("w1"))
        assertEquals(args.email, Email.unsafe("ada@example.com"))
        assertEquals(args.partySize, PositiveInt.unsafe(3))
        assertEquals(args.notes, None)
      case Left(errors) => fail(s"expected typed args, got: $errors")

  test("FormSchema maps an enum command-arg field to FieldDef.Enum (no Int/String downgrade)"):
    val form = FormSchema[SetRsvp]

    assertEquals(form.field("rsvp").map(_.inputKind), Some(FormInputKind.Select))
    assertEquals(
      form.field("rsvp").map(_.fieldDef),
      Some(
        FieldDef.Enum(
          required = true,
          enumName = EnumName("Rsvp"),
          values = List("Yes", "No", "Maybe")
        )
      )
    )

    // A raw value outside the enum's cases is rejected client-side.
    assert(form.field("rsvp").get.coerce("Nope", Locale.En).isLeft)
    assertEquals(
      form.field("rsvp").get.coerce("Nope", Locale.En).left.toOption.get.map(_.code.value),
      List("INVALID_ENUM_VALUE")
    )

    // A valid case name parses straight back to the typed enum — the model is preserved on the wire.
    summon[FormSchema[SetRsvp]].parse(Map("weddingId" -> "w1", "rsvp" -> "Maybe"), Locale.En) match
      case Right(args) =>
        assertEquals(args.weddingId, RefTo[Wedding]("w1"))
        assertEquals(args.rsvp, Rsvp.Maybe)
      case Left(errors) => fail(s"expected typed enum args, got: $errors")

  test("Html.empty is a sound, inert Html[M] node (renders an invisible <template>)"):
    // Types as Html[M] both explicitly and via expected-type inference — the whole point is that it
    // fits where `text("")` (an Elem[Nothing]) does not. It is a real Html node (no unchecked cast,
    // which Scala.js would reject at runtime), rendered by the browser as nothing.
    val explicit: Html[Unit] = Html.empty[Unit]
    val inferred: Html[Unit] = Html.empty

    assertEquals(render(explicit), "<template></template>")
    assertEquals(render(inferred), "<template></template>")

  test("FormHandle keeps values and field errors for typed forms"):
    val handle =
      FormHandle[AddGuest](Locale.En)
        .setDraft("weddingId", "w1")
        .setDraft("email", "not-email")
        .setDraft("partySize", "0")

    assertEquals(handle.valueOf("email"), "not-email")

    val next = handle.validate

    assertEquals(next.errorsOf("email").map(_.code.value), List("INVALID_EMAIL"))
    assertEquals(next.errorsOf("partySize").map(_.code.value), List("MUST_BE_POSITIVE"))
    assertEquals(next.errorsOf("weddingId"), Nil)

  test("FormHandle accepts compile-time checked field selectors"):
    val handle =
      FormHandle[AddGuest](Locale.En)
        .setDraft(_.weddingId, "w1")
        .setDraft(_.email, "not-email")
        .setDraft(_.partySize, "0")

    assertEquals(handle.valueOf(_.email), "not-email")

    val next = handle.validate

    assertEquals(next.errorsOf(_.email).map(_.code.value), List("INVALID_EMAIL"))
    assertEquals(next.errorsOf(_.partySize).map(_.code.value), List("MUST_BE_POSITIVE"))
    assertEquals(next.errorsOf(_.weddingId), Nil)

  test("CommandFormHandle.submit dispatches valid typed command args"):
    val handle =
      AddGuestCommand.form
        .setDraft("weddingId", "w1")
        .setDraft("email", " ADA@EXAMPLE.COM ")
        .setDraft("partySize", "3")

    val (next, out) = handle.submit

    assertEquals(next.errors, Map.empty)
    assert(next.submitting)
    out match
      case command @ PageEffect.Command(spec, args, _) =>
        assertEquals(command.spec.name, AddGuestCommand.name)
        assertEquals(command.reqId, next.lastReqId)
        assert(next.lastReqId.nonEmpty)
        assertEquals(
          spec.argsEncoder(args).asObject.map(_.toMap),
          Some(
            Map(
              "weddingId" -> RefTo[Wedding]("w1").asJson,
              "email" -> Email.unsafe("ada@example.com").asJson,
              "partySize" -> PositiveInt.unsafe(3).asJson,
              "notes" -> Json.Null
            )
          )
        )
      case other => fail(s"expected PageEffect.Command, got: $other")

  test("CommandSpec.canRun and PageEffect.Command.canRun expose command auth for UI"):
    val db = TypedDb.detached[Any](Map.empty)
    val user = testUser(RefTo[User]("u1"))
    val args = AddGuest(
      weddingId = RefTo[Wedding]("w1"),
      email = Email.unsafe("ada@example.com"),
      partySize = PositiveInt.unsafe(3),
      notes = None
    )

    assert(!AuthenticatedAddGuestCommand.canRun(args, None, db, ()))
    assert(AuthenticatedAddGuestCommand.canRun(args, Some(user), db, ()))

    val out: PageEffect[Nothing, Any, Unit] =
      PageEffect.Command(AuthenticatedAddGuestCommand, args)
    out match
      case command @ PageEffect.Command(_, _, _) =>
        assert(!command.canRun(None, db, ()))
        assert(command.canRun(Some(user), db, ()))
      case other => fail(s"expected PageEffect.Command, got: $other")

  test("CommandFormHandle.submit with actor applies local command auth before dispatch"):
    val db = TypedDb.detached[Any](Map.empty)
    val user = testUser(RefTo[User]("u1"))
    val handle: CommandFormHandle[Any, Unit, AddGuest] =
      AuthenticatedAddGuestCommand.form
        .setDraft("weddingId", "w1")
        .setDraft("email", "ada@example.com")
        .setDraft("partySize", "3")

    val (blocked, blockedOut) = handle.submit(None, db, ())

    assertEquals(blockedOut, PageEffect.None)
    assert(!blocked.submitting)
    assertEquals(blocked.formErrors.map(_.code.value), List("REQUIRES_LOGIN"))

    val (submitted, submittedOut) = handle.submit(Some(user), db, ())
    assert(submitted.submitting)
    submittedOut match
      case PageEffect.Command(_, _, _) => ()
      case other => fail(s"expected PageEffect.Command, got: $other")

  test("CommandFormHandle.submit keeps invalid form local and does not dispatch"):
    val handle =
      AddGuestCommand.form
        .setDraft("weddingId", "w1")
        .setDraft("email", "nope")
        .setDraft("partySize", "0")

    val (next, out) = handle.submit

    assertEquals(out, PageEffect.None)
    assert(!next.submitting)
    assertEquals(next.lastReqId, None)
    assertEquals(next.errorsOf("email").map(_.code.value), List("INVALID_EMAIL"))
    assertEquals(next.errorsOf("partySize").map(_.code.value), List("MUST_BE_POSITIVE"))

  test("CommandFormHandle.submit ignores double submit while a request is in flight"):
    val handle =
      AddGuestCommand.form
        .setDraft("weddingId", "w1")
        .setDraft("email", "ada@example.com")
        .setDraft("partySize", "3")

    val (submitted, firstOut) = handle.submit
    val (stillSubmitted, secondOut) = submitted.submit

    firstOut match
      case PageEffect.Command(_, _, _) => ()
      case other => fail(s"expected PageEffect.Command, got: $other")
    assertEquals(secondOut, PageEffect.None)
    assertEquals(stillSubmitted, submitted)

  test("CommandFormHandle.confirm clears submitting for the matching request"):
    val handle =
      AddGuestCommand.form
        .setDraft("weddingId", "w1")
        .setDraft("email", "ada@example.com")
        .setDraft("partySize", "3")

    val (submitted, out) = handle.submit
    val reqId = commandReqId(out)
    val confirmed = submitted.confirm(reqId)

    assert(!confirmed.submitting)
    assertEquals(confirmed.lastReqId, None)
    assertEquals(confirmed.valueOf(_.email), "ada@example.com")

  test("CommandFormHandle.confirm ignores stale request ids"):
    val handle =
      AddGuestCommand.form
        .setDraft("weddingId", "w1")
        .setDraft("email", "ada@example.com")
        .setDraft("partySize", "3")

    val (submitted, _) = handle.submit

    assertEquals(submitted.confirm(ClientReqId("stale")), submitted)

  test("CommandFormHandle.resetAfter resets only the matching completed request"):
    val handle =
      AddGuestCommand.form
        .setDraft("weddingId", "w1")
        .setDraft("email", "ada@example.com")
        .setDraft("partySize", "3")

    val (submitted, out) = handle.submit
    val reqId = commandReqId(out)
    val reset = submitted.resetAfter(reqId)

    assert(!reset.submitting)
    assertEquals(reset.lastReqId, None)
    assertEquals(reset.edits, Map.empty)

  test("CommandFormHandle.fail unlocks the matching request with a form error"):
    val handle =
      AddGuestCommand.form
        .setDraft("weddingId", "w1")
        .setDraft("email", "ada@example.com")
        .setDraft("partySize", "3")

    val (submitted, out) = handle.submit
    val reqId = commandReqId(out)
    val failed = submitted.fail(reqId, message = TestMessages.text("offline"))

    assert(!failed.submitting)
    assertEquals(failed.lastReqId, None)
    assertEquals(failed.formErrors.map(_.code.value), List("COMMAND_HTTP_ERROR"))
    failed.formErrors match
      case List(ValidationError.Form(_, message, _)) =>
        assertEquals(message, TestMessages.text("offline"))
      case other => fail(s"expected one form error, got: $other")

  test("fail defaults to the framework's own transport message"):
    // The default matters: the shell calls `fail` with no message when the request never came
    // back, and a bare `COMMAND_HTTP_ERROR` on screen is the thing this replaced.
    val handle =
      AddGuestCommand.form
        .setDraft(_.weddingId, "w1")
        .setDraft(_.email, "ada@example.com")
        .setDraft(_.partySize, "2")
    val (submitted, out) = handle.submit
    val failed = submitted.fail(commandReqId(out))
    assertEquals(failed.formErrors.map(_.code.value), List("COMMAND_HTTP_ERROR"))
    assertEquals(
      failed.formErrors.map(_.message),
      List(Message(FrameworkCopy.commandHttpError))
    )
    assertEquals(
      marcel.i18n.t(failed.formErrors.head.message),
      "The action could not be completed."
    )

  test("a server rejection reaches the form with the server's own message, whatever its shape"):
    // Every `OperationError` variant, because the projection is where an app's carefully written
    // sentence used to be dropped in favour of the bare code.
    val message = TestMessages.text("The {time} slot is taken.", "time" -> "14:00")
    val handle =
      AddGuestCommand.form
        .setDraft(_.weddingId, "w1")
        .setDraft(_.email, "ada@example.com")
        .setDraft(_.partySize, "2")

    def rejectWith(error: OperationError): CommandFormHandle[Nothing, Unit, AddGuest] =
      val (submitted, out) = handle.submit
      submitted.reject(commandReqId(out), List(error))

    val onField = rejectWith(OperationError.Field("email", "SLOT_TAKEN", message))
    assertEquals(onField.errorsOf(_.email).map(_.message), List(message))
    val onConflictField =
      rejectWith(OperationError.Conflict(Some("email"), "SLOT_TAKEN", message))
    assertEquals(onConflictField.errorsOf(_.email).map(_.message), List(message))
    val formLevel = List(
      OperationError.Form("SLOT_TAKEN", message),
      OperationError.Conflict(None, "SLOT_TAKEN", message),
      OperationError.Reference(EntityName("slot"), Ref("s1"), "SLOT_TAKEN", message),
      OperationError.Permission("SLOT_TAKEN", message)
    )
    formLevel.foreach { error =>
      val rejected = rejectWith(error)
      assertEquals(rejected.formErrors.map(_.code.value), List("SLOT_TAKEN"), s"for $error")
      assertEquals(rejected.formErrors.map(_.message), List(message), s"for $error")
    }

  test("CommandFormHandle supports typed field selectors"):
    val handle =
      AddGuestCommand.form
        .setDraft(_.weddingId, "w1")
        .setDraft(_.email, " ADA@EXAMPLE.COM ")
        .setDraft(_.partySize, "3")

    val (next, out) = handle.submit

    assertEquals(next.errorsOf(_.email), Nil)
    out match
      case PageEffect.Command(spec, args, _) =>
        assertEquals(spec.name, AddGuestCommand.name)
        assertEquals(
          spec.argsEncoder(args).asObject.flatMap(_("email")),
          Some(Email.unsafe("ada@example.com").asJson)
        )
      case other => fail(s"expected PageEffect.Command, got: $other")

  test("CommandFormHandle.reject attaches matching server field errors to the form"):
    val handle =
      AddGuestCommand.form
        .setDraft(_.weddingId, "w1")
        .setDraft(_.email, "taken@example.com")
        .setDraft(_.partySize, "3")

    val (submitted, out) = handle.submit
    val reqId = commandReqId(out)

    val rejected = submitted.reject(
      reqId,
      List(
        OperationError.Field(
          "email",
          "EMAIL_TAKEN",
          TestMessages.text("email already taken")
        )
      )
    )

    assertEquals(rejected.errorsOf(_.email).map(_.code.value), List("EMAIL_TAKEN"))
    assert(!rejected.submitting)
    assertEquals(rejected.lastReqId, None)

  test("CommandFormHandle.reject keeps server form errors on the form handle"):
    val handle =
      AddGuestCommand.form
        .setDraft(_.weddingId, "w1")
        .setDraft(_.email, "ada@example.com")
        .setDraft(_.partySize, "3")

    val (submitted, out) = handle.submit
    val reqId = commandReqId(out)

    val rejected = submitted.reject(
      reqId,
      List(
        OperationError.Form("CAPACITY_FULL", TestMessages.text("capacity is full"))
      )
    )

    assertEquals(rejected.formErrors.map(_.code.value), List("CAPACITY_FULL"))
    assert(!rejected.submitting)
    assertEquals(rejected.lastReqId, None)

  test("CommandFormHandle.submit clears clearOnConfirm fields immediately (optimistic)"):
    val handle =
      AddGuestCommand.form.clearOnConfirm
        .setDraft(_.weddingId, "w1")
        .setDraft(_.email, "ada@example.com")
        .setDraft(_.partySize, "3")

    val (submitted, _) = handle.submit

    assertEquals(submitted.edits, Map.empty)
    assert(submitted.submitting)

  test("CommandFormHandle.reject restores the submitted values on a clearOnConfirm form"):
    val handle =
      AddGuestCommand.form.clearOnConfirm
        .setDraft(_.weddingId, "w1")
        .setDraft(_.email, "taken@example.com")
        .setDraft(_.partySize, "3")

    val (submitted, out) = handle.submit
    assertEquals(submitted.edits, Map.empty)
    val reqId = commandReqId(out)

    val rejected = submitted.reject(
      reqId,
      List(
        OperationError.Field(
          "email",
          "EMAIL_TAKEN",
          TestMessages.text("email already taken")
        )
      )
    )

    assertEquals(rejected.valueOf(_.email), "taken@example.com")
    assertEquals(rejected.valueOf(_.weddingId), "w1")
    assertEquals(rejected.errorsOf(_.email).map(_.code.value), List("EMAIL_TAKEN"))
    assert(!rejected.submitting)

  test("CommandFormHandle.fail restores the submitted values on a clearOnConfirm form"):
    val handle =
      AddGuestCommand.form.clearOnConfirm
        .setDraft(_.weddingId, "w1")
        .setDraft(_.email, "ada@example.com")
        .setDraft(_.partySize, "3")

    val (submitted, out) = handle.submit
    assertEquals(submitted.edits, Map.empty)
    val reqId = commandReqId(out)

    val failed = submitted.fail(reqId, message = TestMessages.text("offline"))

    assertEquals(failed.valueOf(_.email), "ada@example.com")
    assertEquals(failed.valueOf(_.weddingId), "w1")
    assertEquals(failed.valueOf(_.partySize), "3")
    assertEquals(failed.formErrors.map(_.code.value), List("COMMAND_HTTP_ERROR"))
    assert(!failed.submitting)

  test("CommandFormHandle.reject ignores stale server errors"):
    val handle =
      AddGuestCommand.form
        .setDraft(_.weddingId, "w1")
        .setDraft(_.email, "ada@example.com")
        .setDraft(_.partySize, "3")

    val (submitted, _) = handle.submit
    val rejected = submitted.reject(
      ClientReqId("stale"),
      List(
        OperationError.Field(
          "email",
          "EMAIL_TAKEN",
          TestMessages.text("email already taken")
        )
      )
    )

    assertEquals(rejected.errorsOf(_.email), Nil)
    assertEquals(rejected.lastReqId, submitted.lastReqId)

  test("FormUi.input wires field identity, invalid aria and submitting disabled state"):
    val handle =
      AddGuestCommand.form
        .setDraft(_.weddingId, "w1")
        .setDraft(_.email, "taken@example.com")
        .setDraft(_.partySize, "3")

    val (submitted, out) = handle.submit
    val reqId = commandReqId(out)
    val rejected = submitted.reject(
      reqId,
      List(
        OperationError.Field(
          "email",
          "EMAIL_TAKEN",
          TestMessages.text("email already taken")
        )
      )
    )

    val outHtml = render(
      FormUi.input[String, AddGuest, Email](
        form = rejected,
        selector = _.email,
        inputType = InputType.Email,
        elemId = "guest-email",
        onInput = observation => Input.Value.empty.updated(observation).value
      )
    )

    assertEquals(outHtml.contains("name=\"email\""), true)
    assertEquals(outHtml.contains("id=\"guest-email\""), true)
    assertEquals(outHtml.contains("value=\"taken@example.com\""), true)
    assertEquals(outHtml.contains("aria-invalid=\"true\""), true)
    assertEquals(outHtml.contains("aria-describedby=\"guest-email-error\""), true)
    assert(!outHtml.contains("disabled=\"\""))

  test("FormUi.input makes fields read-only while the form is submitting"):
    val handle =
      AddGuestCommand.form
        .setDraft(_.weddingId, "w1")
        .setDraft(_.email, "ada@example.com")
        .setDraft(_.partySize, "3")

    val (submitted, _) = handle.submit
    val outHtml = render(
      FormUi.input[String, AddGuest, Email](
        form = submitted,
        selector = _.email,
        inputType = InputType.Email,
        onInput = observation => Input.Value.empty.updated(observation).value
      )
    )

    assertEquals(outHtml.contains("readonly=\"\""), true)

  test("FormUi.fieldErrors renders the server's message with a stable error id"):
    val handle =
      AddGuestCommand.form
        .setDraft(_.weddingId, "w1")
        .setDraft(_.email, "taken@example.com")
        .setDraft(_.partySize, "3")

    val (submitted, out) = handle.submit
    val reqId = commandReqId(out)
    val rejected = submitted.reject(
      reqId,
      List(
        OperationError.Field(
          "email",
          "EMAIL_TAKEN",
          TestMessages.text("email already taken")
        )
      )
    )

    val outHtml =
      render(FormUi.fieldErrors[String, AddGuest, Email](rejected, _.email, elemId = "guest-email"))

    assertEquals(outHtml.contains("data-slot=\"field-errors\""), true)
    assertEquals(outHtml.contains("role=\"alert\""), true)
    assertEquals(outHtml.contains("id=\"guest-email-error\""), true)
    assertEquals(outHtml.contains("email already taken"), true)

  test("FormUi.formErrors renders the form-level message"):
    val handle =
      AddGuestCommand.form
        .setDraft(_.weddingId, "w1")
        .setDraft(_.email, "ada@example.com")
        .setDraft(_.partySize, "3")

    val (submitted, out) = handle.submit
    val reqId = commandReqId(out)
    val failed = submitted.fail(reqId, code = "COMMAND_HTTP_ERROR")

    val outHtml = render(FormUi.formErrors[String, AddGuest](failed, elemId = "add-guest-errors"))

    assertEquals(outHtml.contains("data-slot=\"form-errors\""), true)
    assertEquals(outHtml.contains("id=\"add-guest-errors\""), true)
    assertEquals(outHtml.contains(FrameworkCopy.commandHttpError.source), true)

  test("FormUi.submitButton is busy, not disabled, while submitting"):
    val handle =
      AddGuestCommand.form
        .setDraft(_.weddingId, "w1")
        .setDraft(_.email, "ada@example.com")
        .setDraft(_.partySize, "3")

    val (submitted, _) = handle.submit
    val outHtml =
      render(FormUi.submitButton[String, AddGuest](submitted, idle = "Add guest", busy = "Adding"))

    assertEquals(outHtml.contains("type=\"submit\""), true)
    assertEquals(outHtml.contains("aria-busy=\"true\""), true)
    assertEquals(outHtml.contains("aria-disabled=\"true\""), true)
    assertEquals(outHtml.contains(" disabled=\"\""), false)
    assertEquals(outHtml.contains("Adding"), true)
    assertEquals(outHtml.contains("role=\"status\""), true)

  test("SchemaForm.required fails loudly when generated code and schema drift"):
    val schema = SchemaDoc(entities = Nil, commands = Nil, secrets = Nil)

    interceptMessage[IllegalArgumentException]("unknown entity: guest"):
      SchemaForm.required(schema, EntityName("guest"))
