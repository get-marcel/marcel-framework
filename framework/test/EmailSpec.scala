package marcel.test

import io.circe.{Decoder, Encoder, Json}
import marcel.values.{DomainPrimitiveFailure, Email}
import munit.FunSuite

class EmailSpec extends FunSuite:

  test("parse accepts a typical address"):
    assertEquals(Email.parse("alice@example.com").map(_.value), Right("alice@example.com"))

  test("parse trims surrounding whitespace"):
    assertEquals(Email.parse("  bob@example.com  ").map(_.value), Right("bob@example.com"))

  test("parse lowercases the whole address (login dedup)"):
    assertEquals(Email.parse("Alice@Example.COM").map(_.value), Right("alice@example.com"))

  test("parse accepts plus-tagged local-part"):
    assertEquals(
      Email.parse("alice+filter@example.com").map(_.value),
      Right("alice+filter@example.com")
    )

  test("parse rejects missing '@'"):
    assertEquals(Email.parse("not-an-email"), Left(DomainPrimitiveFailure.InvalidEmail))

  test("parse rejects missing domain dot"):
    assert(Email.parse("alice@localhost").isLeft)

  test("parse rejects internal whitespace"):
    assert(Email.parse("alice @example.com").isLeft)
    assert(Email.parse("alice@exa mple.com").isLeft)

  test("parse rejects empty string"):
    assert(Email.parse("").isLeft)
    assert(Email.parse("   ").isLeft)

  test("parse rejects null"):
    assert(Email.parse(null).isLeft)

  test("parse rejects addresses over 254 chars"):
    val tooLong = "a" * 250 + "@x.co"
    assert(Email.parse(tooLong).isLeft)

  test("Encoder writes a JSON string"):
    val e = Email.parse("alice@example.com").toOption.get
    assertEquals(Encoder[Email].apply(e), Json.fromString("alice@example.com"))

  test("Decoder accepts a valid JSON string"):
    val parsed = Decoder[Email].decodeJson(Json.fromString("alice@example.com"))
    assertEquals(parsed.map(_.value), Right("alice@example.com"))

  test("Decoder normalizes (the wire value may have been bypassed)"):
    val parsed = Decoder[Email].decodeJson(Json.fromString("ALICE@example.com"))
    assertEquals(parsed.map(_.value), Right("alice@example.com"))

  test("Decoder rejects malformed JSON string (no silent smuggling)"):
    val parsed = Decoder[Email].decodeJson(Json.fromString("nope"))
    assert(parsed.isLeft)

  test("two parsed copies of the same address are equal"):
    val a = Email.parse("alice@example.com").toOption.get
    val b = Email.parse("ALICE@example.com").toOption.get
    assertEquals(a, b)
