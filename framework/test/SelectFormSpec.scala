package marcel.test

import io.circe.Decoder
import marcel.codec.*
import marcel.core.*
import marcel.forms.*
import marcel.schema.*
import marcel.i18n.Locale
import munit.FunSuite

class SelectFormSpec extends FunSuite:
  enum Choice derives EnumCodec:
    case BRL, USD

  final case class Args(
      requiredChoice: Choice,
      optionalChoice: Option[Choice],
      textChoice: Option[String]
  ) derives MarcelCodec

  final case class RefArgs(reference: String) derives MarcelCodec
  object RefArgs:
    given FormSchema[RefArgs] =
      val derived = FormSchema.fromProduct[RefArgs]
      new FormSchema.Impl[RefArgs](
        SchemaForm(
          derived.form.entity.copy(fields =
            derived.form.entity.fields.updated(
              "reference",
              FieldDef.Ref(required = true, entity = EntityName("Choice"))
            )
          )
        ),
        summon[Decoder[RefArgs]],
        MarcelValidator.none[RefArgs]
      )

  private def valid: FormHandle[Args] =
    FormHandle[Args](Locale.En)
      .setDraft("requiredChoice", "BRL")
      .setDraft("optionalChoice", "USD")

  test("rejected optional selection blocks parse even when raw becomes empty"):
    val rejected = valid.setDraft("optionalChoice", "").rejectSelect("optionalChoice")
    assertEquals(
      rejected.parse.left.toOption.toList.flatten.map(_.code.value),
      List("INVALID_SELECT_VALUE")
    )
    assertEquals(
      rejected.errorsOf("optionalChoice").map(_.code.value),
      List("INVALID_SELECT_VALUE")
    )
    assertEquals(
      rejected.setDraft("optionalChoice", "USD").parse,
      Right(Args(Choice.BRL, Some(Choice.USD), None))
    )

  test("rejected selection blocks parse even when its raw enum value is valid"):
    val rejected = valid.rejectSelect("requiredChoice")
    assertEquals(
      rejected.parse.left.toOption.toList.flatten.map(_.code.value),
      List("INVALID_SELECT_VALUE")
    )
    assertEquals(
      rejected.setDraft("requiredChoice", "BRL").parse,
      Right(Args(Choice.BRL, Some(Choice.USD), None))
    )

  test("rejected Select on a string field blocks otherwise valid raw input"):
    val accepted = valid.setDraft("textChoice", "unlisted")
    assertEquals(accepted.parse, Right(Args(Choice.BRL, Some(Choice.USD), Some("unlisted"))))
    val rejected = accepted.rejectSelect("textChoice")
    assertEquals(
      rejected.parse.left.toOption.toList.flatten.map(_.code.value),
      List("INVALID_SELECT_VALUE")
    )
    assertEquals(
      rejected.setDraft("textChoice", "BRL").parse,
      Right(Args(Choice.BRL, Some(Choice.USD), Some("BRL")))
    )

  test("rejected Select on a reference field blocks an unknown but schema-parseable wire"):
    val accepted = FormHandle[RefArgs](Locale.En).setDraft("reference", "unlisted")
    assertEquals(accepted.parse, Right(RefArgs("unlisted")))
    val rejected = accepted.rejectSelect("reference")
    assertEquals(
      rejected.parse.left.toOption.toList.flatten.map(_.code.value),
      List("INVALID_SELECT_VALUE")
    )
    assertEquals(rejected.setDraft("reference", "known").parse, Right(RefArgs("known")))

  test("external feedback cannot turn a rejected selection into a valid parse"):
    val rejected = valid
      .rejectSelect("optionalChoice")
      .withErrors(
        List(ValidationError.Field("optionalChoice", ValidationCode.fromServer("SERVER")))
      )
      .clearErrors
    assertEquals(
      rejected.errorsOf("optionalChoice").map(_.code.value),
      List("INVALID_SELECT_VALUE")
    )
    assertEquals(
      rejected.parse.left.toOption.toList.flatten.map(_.code.value),
      List("INVALID_SELECT_VALUE")
    )
    assertEquals(rejected.reset.errorsOf("optionalChoice"), Nil)
