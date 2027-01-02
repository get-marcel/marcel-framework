package marcel.test

import io.circe.{Decoder, Json}
import io.circe.syntax.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.ShownRows
import marcel.forms.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.server.*
import marcel.values.*
import marcel.codec.Codecs.given
import marcel.effects.{Clock, SystemClock}
import marcel.i18n.Messages
import munit.FunSuite

class PhoneOperationValidationSpec extends FunSuite:
  final case class Contact(phone: PhoneNumber, alternatePhone: Option[PhoneNumber])
      derives MarcelCodec

  private object SaveContact extends CommandSpec[Any, Unit, Contact, Unit]:
    def access: AccessRule[Any, Unit, Contact, Unit] = AccessRule.public[Any, Contact]
    def validate(args: Contact, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: Contact, db: TypedDb[Any]): List[EventDraft] = Nil

  private object SaveContactHandler
      extends CommandHandler[Any, Unit, Any, Contact, Unit](SaveContact):
    def handle(args: Contact, proof: Unit, ports: Any)(using
        TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] = Right(Nil)

  private object ReadContact extends QuerySpec[Any, Unit, Contact, Unit, Contact]:
    def access: AccessRule[Any, Unit, Contact, Unit] = AccessRule.public[Any, Contact]

  private object ReadContactHandler
      extends ServerQueryHandler[Any, Unit, Any, Contact, Unit, Contact](ReadContact):
    def run(args: Contact, proof: Unit, ports: Any)(using
        TypedDb[Any]
    ): Either[OperationError, Contact] = Right(args)

  private def command(raw: Json): Either[List[OperationError], List[EventDraft]] =
    SaveContactHandler.handleFromJson(
      TypedDb.detached(Map.empty),
      raw,
      None,
      (),
      SystemClock,
      (),
      RowReader.EveryRow,
      ShownRows.Unplaced
    )

  private def query(raw: Json): Either[List[OperationError], Json] =
    ReadContactHandler.runFromJsonErrors(TypedDb.detached(Map.empty), raw, None, (), ())

  private def rejections(raw: Json): List[List[OperationError]] =
    List(
      command(raw).fold(identity, result => fail(s"Expected command rejection, got $result")),
      query(raw).fold(identity, result => fail(s"Expected query rejection, got $result"))
    )

  private def assertPhoneError(errors: List[OperationError], field: String): Unit =
    assertEquals(
      errors,
      List(OperationError.Field(field, "INVALID_PHONE", ValidationCode.InvalidPhone.message))
    )
    FrameworkCatalog.assertRenders(
      OperationError.message(errors.head),
      "Enter a valid phone number",
      "Informe um telefone válido"
    )

  test("command and query decoding retain the invalid phone field and translatable message"):
    val raw = Json.obj("phone" -> Json.fromString("abc"), "alternatePhone" -> Json.Null)
    rejections(raw).foreach(errors => assertPhoneError(errors, "phone"))

  test("an invalid present optional phone is attributed to the optional field"):
    val raw = Json.obj(
      "phone" -> Json.fromString("(11) 98765-4321"),
      "alternatePhone" -> Json.fromString("abc")
    )
    rejections(raw).foreach(errors => assertPhoneError(errors, "alternatePhone"))

  test("valid phone spellings keep their existing canonical command and query behavior"):
    val raw = Json.obj(
      "phone" -> Json.fromString("(11) 98765-4321"),
      "alternatePhone" -> Json.fromString("+55 11 98765-4321")
    )
    assertEquals(command(raw), Right(Nil))
    assertEquals(
      query(raw),
      Right(
        Json.obj(
          "phone" -> Json.fromString("11987654321"),
          "alternatePhone" -> Json.fromString("+5511987654321")
        )
      )
    )

  test("a primitive phone decoder failure without a field retains translated form feedback"):
    val failure = Decoder[PhoneNumber]
      .decodeJson(Json.fromString("abc"))
      .fold(identity, value => fail(s"Expected invalid phone, got $value"))
    val error = OperationErrors.fromDecodingFailure(failure)
    assertEquals(error, OperationError.Form("INVALID_PHONE", ValidationCode.InvalidPhone.message))
    FrameworkCatalog.assertRenders(
      OperationError.message(error),
      "Enter a valid phone number",
      "Informe um telefone válido"
    )

  test("the wire preserves the structured rejection and renders text for the requested language"):
    val raw = Json.obj("phone" -> Json.fromString("abc"), "alternatePhone" -> Json.Null)
    val errors = rejections(raw).head
    val error = errors.head
    assertEquals(error.asJson.as[OperationError], Right(error))
    assertEquals(error.asJson.hcursor.get[String]("field"), Right("phone"))
    assertEquals(error.asJson.hcursor.get[String]("code"), Right("INVALID_PHONE"))
    val english = OperationRejectedBody.of(errors, Messages.source).asJson
    val portuguese = OperationRejectedBody.of(errors, FrameworkCatalog.ptBr).asJson
    assertEquals(
      english.hcursor.downField("errors").downArray.get[String]("text"),
      Right("Enter a valid phone number")
    )
    assertEquals(
      portuguese.hcursor.downField("errors").downArray.get[String]("text"),
      Right("Informe um telefone válido")
    )
