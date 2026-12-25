package marcel.cli.naming

import io.circe.Json
import io.circe.parser.decode
import io.circe.syntax.*
import munit.FunSuite

import java.util.Locale

class CaseNameSpec extends FunSuite:

  private enum Shade extends KebabWireName:
    case DeepBlue, I18nRed

  private object Shade extends KebabWireNameCodecs[Shade]

  test("case names split into words at each lower-to-upper boundary") {
    assertEquals(CaseName.words("I18nCreated"), List("I18n", "Created"))
    assertEquals(CaseName.words("Scaffold"), List("Scaffold"))
    assertEquals(CaseName.words(""), Nil)
    assertEquals(CaseName.upperSnake("DirectIoInHandler"), "DIRECT_IO_IN_HANDLER")
    assertEquals(CaseName.kebab("InvalidContract"), "invalid-contract")
    assertEquals(CaseName.kebab("I18nUpdated"), "i18n-updated")
  }

  test("a kebab-case spelling names the case it was derived from") {
    assertEquals(CaseName.fromKebab("manage-orders"), "ManageOrders")
    assertEquals(CaseName.fromKebab("owner"), "Owner")
    assertEquals(CaseName.kebab(CaseName.fromKebab("i18n-updated")), "i18n-updated")
  }

  test("a word starts only after a lowercase letter or digit, never after other characters") {
    assertEquals(CaseName.kebab("mark_Paid"), "mark_paid")
    assertEquals(CaseName.kebab("Mark Paid"), "mark paid")
    assertEquals(CaseName.kebab("sendHTTP"), "send-http")
  }

  test("a word starts only at an ASCII capital, never at another capital letter") {
    assertEquals(CaseName.kebab("pagarÁgua"), "pagarágua")
    assertEquals(CaseName.words("pagarÁguaFria"), List("pagarÁgua", "Fria"))
  }

  test("wire names ignore the default locale") {
    val originalLocale = Locale.getDefault
    Locale.setDefault(Locale.forLanguageTag("tr-TR"))
    try
      assertEquals(CaseName.kebab("ImmutableRecord"), "immutable-record")
      assertEquals(CaseName.upperSnake("I18nFileInvalid"), "I18N_FILE_INVALID")
    finally Locale.setDefault(originalLocale)
  }

  test("kebab wire values round-trip and reject unknown spellings") {
    Shade.values.foreach(shade => assertEquals(shade.asJson.as[Shade], Right(shade)))
    assertEquals(Shade.I18nRed.asJson.noSpaces, "\"i18n-red\"")
    assertEquals(Shade.DeepBlue.wireName, "deep-blue")
    assert(decode[Shade]("\"deep_blue\"").isLeft)
  }

  test("an unknown kebab wire value names every accepted spelling") {
    assertEquals(
      Json.fromString("some").as[Shade].left.map(_.message),
      Left("expected one of deep-blue, i18n-red, got 'some'")
    )
  }

  test("an unknown wire name lists the first ten spellings and counts the rest") {
    val decoder = CaseName.decoder((1 to 12).map(number => s"c$number"))(identity)
    assertEquals(
      decoder.decodeJson(Json.fromString("nope")).left.map(_.message),
      Left("expected one of c1, c2, c3, c4, c5, c6, c7, c8, c9, c10 and 2 more, got 'nope'")
    )
  }
