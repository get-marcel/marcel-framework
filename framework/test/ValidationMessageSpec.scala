package marcel.test

import java.time.LocalTime
import io.circe.Json
import marcel.core.*
import marcel.forms.*
import marcel.i18n.*
import munit.FunSuite

/** Validation failures as sentences.
  *
  * A `ValidationCode` carries the English TEMPLATE its message renders from, so a form shows "Must
  * have at least 3 characters" instead of `MIN_LENGTH` — in English and, through the framework
  * catalog, in Portuguese from the same value.
  */
class ValidationMessageSpec extends FunSuite:

  private val ptBrCatalog: Catalog = FrameworkCatalog.ptBrCatalog

  private val ptBr: Messages = FrameworkCatalog.ptBr

  private val builtInCodes = List(
    ValidationCode.MustBeNonEmpty,
    ValidationCode.MinLength,
    ValidationCode.MaxLength,
    ValidationCode.LengthOutOfRange,
    ValidationCode.MustBePositive,
    ValidationCode.MustBeNonNegative,
    ValidationCode.MustBeBetween,
    ValidationCode.MustBeWholeNumber,
    ValidationCode.InvalidEmail,
    ValidationCode.InvalidUrl,
    ValidationCode.InvalidSlug,
    ValidationCode.InvalidHexColor,
    ValidationCode.RequiredFieldMissing,
    ValidationCode.UnknownField,
    ValidationCode.TypeMismatch,
    ValidationCode.InvalidEnumValue,
    ValidationCode.InvalidForm,
    ValidationCode.InvalidTime,
    ValidationCode.TimeBeforeMinimum,
    ValidationCode.TimeAfterMaximum,
    ValidationCode.TimeOutsideOvernightRange,
    ValidationCode.TimeStepMismatch
  )

  test("a constraint failure renders its template in English and in pt-BR"):
    val error = FieldConstraint
      .validateOne("name", Json.fromString("Al"), FieldConstraint.MinLength(3))
      .getOrElse(fail("expected a MIN_LENGTH failure"))
    assertEquals(error.code.value, "MIN_LENGTH")
    assertEquals(Messages.source(error.message), "Must have at least 3 characters")
    assertEquals(ptBr(error.message), "Precisa ter pelo menos 3 caracteres")

  test("the parameter names the rules supply match the templates' placeholders"):
    val between = FieldConstraint
      .validateOne("guests", Json.fromInt(99), FieldConstraint.Between(1, 4))
      .getOrElse(fail("expected a MUST_BE_BETWEEN failure"))
    assertEquals(Messages.source(between.message), "Must be between 1 and 4")
    assertEquals(ptBr(between.message), "Precisa estar entre 1 e 4")

  test("a type mismatch persisted with an `expected` argument still renders"):
    val persisted =
      """{"kind":"text","source":"Invalid value",
        |"args":{"expected":{"kind":"text","value":"number"}}}""".stripMargin
    io.circe.parser.decode[Message](persisted) match
      case Right(message) =>
        assertEquals(Messages.source(message), "Invalid value")
        assertEquals(ptBr(message), "Valor inválido")
      case Left(error) => fail(s"persisted type mismatch does not decode: $error")

  test("a custom code can declare its own template with placeholders"):
    val code = ValidationCode.fromDefinition("TOO_MANY_GUESTS", app.Copy.atMostGuests)
    val error = ValidationError.Field("guests", code, code.args("max" -> 10))
    assertEquals(Messages.source(error.message), "At most 10 guests")

  test("a custom code built from a NON-literal code keeps its declared template"):
    // The macro can only check an UPPER_SNAKE literal at compile time; a code assembled at runtime
    // takes the runtime branch, which must still carry the template it was given.
    val runtimeCode = List("TOO", "MANY", "GUESTS").mkString("_")
    val code = ValidationCode.fromDefinition(runtimeCode, app.Copy.atMostGuests)
    assertEquals(code.value, "TOO_MANY_GUESTS")
    val error = ValidationError.Field("guests", code, code.args("max" -> 10))
    assertEquals(Messages.source(error.message), "At most 10 guests")

  test("codes with the same code and sentence are equal across definitions"):
    val fromApp = ValidationCode.custom("SIGN_IN", app.Copy.signIn)
    val fromFramework = ValidationCode.custom("SIGN_IN", FrameworkCopy.signIn)
    assertEquals(fromApp, fromFramework)
    assertEquals(fromApp.hashCode, fromFramework.hashCode)
    assertEquals(List(fromApp, fromFramework).distinct, List(fromApp))
    assertNotEquals(fromApp, ValidationCode.custom("SIGN_IN", app.Copy.slotTaken))

  test("codes whose context and source only join into the same key are not equal"):
    val withContext = ValidationCode.custom("START", FrameworkCopy.intervalStart)
    val lookalike = ValidationCode.custom("START", app.Copy.intervalStartKeyLookalike)
    assertEquals(withContext.definition.key, lookalike.definition.key)
    assertNotEquals(withContext, lookalike)

  test("a NON-literal code that is not UPPER_SNAKE is rejected at runtime"):
    val runtimeCode = List("too", "many", "guests").mkString(" ")
    intercept[IllegalArgumentException](
      ValidationCode.fromDefinition(runtimeCode, app.Copy.atMostGuests)
    )

  test("toOperationError keeps the code as the discriminant and the message as the sentence"):
    val error = ValidationError.Form(ValidationCode.InvalidForm).toOperationError
    assertEquals(OperationError.code(error), "INVALID_FORM")
    assertEquals(OperationError.sourceText(error), "The form has errors")

  test("an explicitly built message survives instead of being rebuilt from the code"):
    // What a server rejection relies on: the app's own wording reaches the form untouched.
    val fromServer = ValidationError.Field(
      "startAt",
      ValidationCode.fromServer("SLOT_TAKEN"),
      TestMessages.text("The {time} slot is already taken.", "time" -> Arg.Text("14:00"))
    )
    assertEquals(Messages.source(fromServer.message), "The 14:00 slot is already taken.")

  test("every built-in template is a framework definition the pt-BR catalog covers"):
    val declared = FrameworkCopy.definitions.messages.map(_.key).toSet
    assertEquals(builtInCodes.map(_.definition.key).filterNot(declared.contains), Nil)

  test("every built-in template has a non-pending entry in the pt-BR catalog"):
    // Declared in `FrameworkCopy` is not the same as translated: a template scaffolded as
    // `null` by `marcel i18n translate` would still render its English to a Portuguese reader.
    val untranslated = builtInCodes
      .map(_.definition.key)
      .filterNot(template => ptBrCatalog.messages.get(template).exists(_ != CatalogEntry.Pending))
    assertEquals(untranslated, Nil, s"untranslated validation templates: $untranslated")

  test("every built-in code renders its message in English and in pt-BR"):
    // One assertion per built-in, because a code whose template is right but whose translation is
    // absent silently ships an English form in a Portuguese app.
    val renderings = List(
      ValidationCode.MustBeNonEmpty -> ("Must not be empty", "Não pode ficar em branco"),
      ValidationCode.MustBePositive -> ("Must be greater than zero", "Precisa ser maior que zero"),
      ValidationCode.MustBeNonNegative -> ("Must be zero or more", "Precisa ser zero ou mais"),
      ValidationCode.InvalidEmail -> ("Enter a valid email address", "Informe um e-mail válido"),
      ValidationCode.InvalidUrl -> ("Enter a valid URL", "Informe uma URL válida"),
      ValidationCode.InvalidHexColor -> ("Choose a valid color", "Escolha uma cor válida"),
      ValidationCode.RequiredFieldMissing -> ("This field is required", "Este campo é obrigatório"),
      ValidationCode.UnknownField -> ("Unknown field", "Campo desconhecido"),
      ValidationCode.TypeMismatch -> ("Invalid value", "Valor inválido"),
      ValidationCode.InvalidTime -> ("Enter a valid time", "Informe um horário válido"),
      ValidationCode.InvalidForm -> ("The form has errors", "O formulário tem erros")
    )
    renderings.foreach { (code, expected) =>
      val (english, portuguese) = expected
      assertEquals(Messages.source(code.message), english)
      assertEquals(ptBr(code.message), portuguese)
    }

  test("a parameterized built-in substitutes its params into both languages"):
    assertEquals(
      ptBr(ValidationCode.MinLength.message(Map("min" -> Arg.Text("3")))),
      "Precisa ter pelo menos 3 caracteres"
    )
    assertEquals(
      ptBr(ValidationCode.MaxLength.message(Map("max" -> Arg.Text("80")))),
      "Precisa ter no máximo 80 caracteres"
    )
    assertEquals(
      ptBr(
        ValidationCode.LengthOutOfRange.message(Map("min" -> Arg.Text("2"), "max" -> Arg.Text("8")))
      ),
      "Precisa ter entre 2 e 8 caracteres"
    )
    val preciseStep = TimeDraftError
      .StepMismatch(1L, LocalTime.of(9, 0, 30))
      .atField("startsAt")
    assertEquals(
      Messages.source(preciseStep.message),
      "Use increments of 0.000000001 seconds from 09:00:30"
    )
    assertEquals(
      ptBr(preciseStep.message),
      "Use intervalos de 0,000000001 segundos a partir de 09:00:30"
    )

  test("every FieldConstraint failure renders with no placeholder left unsubstituted"):
    // The contract behind `FieldConstraint`'s `params`: the names a rule supplies must be exactly
    // the ones its template declares, or the reader is shown a raw `{min}`.
    val failures = List(
      FieldConstraint.NonBlank -> Json.fromString("   "),
      FieldConstraint.MinLength(3) -> Json.fromString("ab"),
      FieldConstraint.MaxLength(2) -> Json.fromString("abc"),
      FieldConstraint.Positive -> Json.fromInt(0),
      FieldConstraint.NonNegative -> Json.fromInt(-1),
      FieldConstraint.Between(1, 4) -> Json.fromInt(9),
      FieldConstraint.Email -> Json.fromString("nope"),
      FieldConstraint.Url -> Json.fromString("nope"),
      FieldConstraint.Slug -> Json.fromString("Not A Slug")
    )
    failures.foreach { (constraint, value) =>
      val error = FieldConstraint
        .validateOne("field", value, constraint)
        .getOrElse(fail(s"expected $constraint to reject $value"))
      List(Messages.source(error.message), ptBr(error.message)).foreach { rendered =>
        assertEquals(
          Catalog.placeholders(rendered),
          Set.empty[String],
          s"$constraint left a placeholder in '$rendered'"
        )
      }
    }

  test("MaxLength names its bound in the message"):
    val error = FieldConstraint
      .validateOne("bio", Json.fromString("abcd"), FieldConstraint.MaxLength(3))
      .getOrElse(fail("expected a MAX_LENGTH failure"))
    assertEquals(error.code.value, "MAX_LENGTH")
    assertEquals(Messages.source(error.message), "Must have at most 3 characters")
    assertEquals(ptBr(error.message), "Precisa ter no máximo 3 caracteres")

  test("fromServer keeps the server's code with the generic sentence as its fallback"):
    val code = ValidationCode.fromServer("SLOT_TAKEN")
    assertEquals(code.value, "SLOT_TAKEN")
    assertEquals(Messages.source(code.message), "Action rejected.")
    assertEquals(ptBr(code.message), "Ação recusada.")

  test("fromServer accepts a code the macro would have rejected instead of throwing"):
    // A client must render whatever the server sent: throwing inside a view over a code shape is a
    // worse failure than showing an odd sentence.
    val code = ValidationCode.fromServer("slot-taken")
    assertEquals(code.value, "slot-taken")
    assertEquals(Messages.source(code.message), "Action rejected.")

  test("the smart constructors build the message from the code's template"):
    assertEquals(
      ValidationError.Field("email", ValidationCode.InvalidEmail),
      ValidationError.Field(
        "email",
        ValidationCode.InvalidEmail,
        ValidationCode.InvalidEmail.message
      )
    )
    assertEquals(
      ValidationError.Form(ValidationCode.InvalidForm),
      ValidationError.Form(ValidationCode.InvalidForm, ValidationCode.InvalidForm.message)
    )
    assertEquals(
      ValidationError.Field
        .fromRuntimeArgs("name", ValidationCode.MinLength, Map("min" -> Arg.Text("2")))
        .message,
      Message(FrameworkCopy.minLength, "min" -> "2")
    )
    assertEquals(
      ValidationError.Form
        .fromRuntimeArgs(
          ValidationCode.MustBeBetween,
          Map("min" -> Arg.Text("1"), "max" -> Arg.Text("4"))
        )
        .message,
      Message(FrameworkCopy.mustBeBetween, "min" -> "1", "max" -> "4")
    )

  test("toOperationError keeps a field error on its field and a form error on the form"):
    ValidationError.Field("email", ValidationCode.InvalidEmail).toOperationError match
      case OperationError.Field(field, code, message, detail) =>
        assertEquals(field, "email")
        assertEquals(code, "INVALID_EMAIL")
        assertEquals(message, ValidationCode.InvalidEmail.message)
        assertEquals(detail, None)
      case other => fail(s"expected a Field error, got: $other")
    ValidationError.Form(ValidationCode.InvalidForm).toOperationError match
      case OperationError.Form(code, message, detail) =>
        assertEquals(code, "INVALID_FORM")
        assertEquals(message, ValidationCode.InvalidForm.message)
        assertEquals(detail, None)
      case other => fail(s"expected a Form error, got: $other")
