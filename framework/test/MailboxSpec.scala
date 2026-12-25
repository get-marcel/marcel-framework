package marcel.test

import marcel.values.Email
import marcel.effects.{Mailbox, MailboxParseError}
import munit.FunSuite

class MailboxSpec extends FunSuite:

  private def parsedParts(raw: String): Either[MailboxParseError, (String, Option[String])] =
    Mailbox.parse(raw).map(mailbox => (mailbox.address.value, mailbox.displayName))

  test("parse accepts a bare address with no display name"):
    assertEquals(parsedParts("noreply@getmarcel.app"), Right(("noreply@getmarcel.app", None)))

  test("parse splits a display name from its bracketed address"):
    assertEquals(
      parsedParts("Marcel <noreply@getmarcel.app>"),
      Right(("noreply@getmarcel.app", Some("Marcel")))
    )

  test("parse unquotes a quoted display name and its escapes"):
    assertEquals(
      parsedParts("\"Acme, Inc.\" <billing@acme.com>"),
      Right(("billing@acme.com", Some("Acme, Inc.")))
    )
    assertEquals(
      parsedParts("\"Say \\\"hi\\\" \\\\ bye\" <a@b.co>"),
      Right(("a@b.co", Some("Say \"hi\" \\ bye")))
    )

  test("parse trims whitespace around the value, the name and the address"):
    assertEquals(
      parsedParts("  Marcel Team   <  NoReply@GetMarcel.app >  "),
      Right(("noreply@getmarcel.app", Some("Marcel Team")))
    )
    assertEquals(parsedParts("noreply@getmarcel.app\r\n"), Right(("noreply@getmarcel.app", None)))

  test("parse treats an empty display name as no display name"):
    assertEquals(parsedParts("<a@b.co>"), Right(("a@b.co", None)))
    assertEquals(parsedParts("\"  \" <a@b.co>"), Right(("a@b.co", None)))

  test("parse rejects an invalid address inside the brackets"):
    assertEquals(parsedParts("Marcel <not-an-email>"), Left(MailboxParseError.InvalidAddress))
    assertEquals(parsedParts("Marcel <>"), Left(MailboxParseError.InvalidAddress))
    assertEquals(parsedParts("not-an-email"), Left(MailboxParseError.InvalidAddress))

  test("parse rejects CR, LF and other control characters that could inject headers"):
    List(
      "Marcel\r\nBcc: victim@evil.com <noreply@getmarcel.app>",
      "Marcel <noreply@getmarcel.app>\r\nBcc: victim@evil.com",
      "noreply@getmarcel.app\nBcc: victim@evil.com",
      "\"Marcel\rTeam\" <noreply@getmarcel.app>",
      "Marcel\u0000 <noreply@getmarcel.app>",
      "Marcel\u0085 <noreply@getmarcel.app>"
    ).foreach(raw => assertEquals(parsedParts(raw), Left(MailboxParseError.ControlCharacter), raw))

  test("parse rejects a missing closing bracket or a stray closing bracket"):
    assertEquals(
      parsedParts("Marcel <noreply@getmarcel.app"),
      Left(MailboxParseError.MalformedAngleBrackets)
    )
    assertEquals(
      parsedParts("Marcel <noreply@getmarcel.app> trailing"),
      Left(MailboxParseError.MalformedAngleBrackets)
    )
    assertEquals(
      parsedParts("noreply@getmarcel.app>"),
      Left(MailboxParseError.MalformedAngleBrackets)
    )

  test("parse rejects quotes or angle brackets left loose in the display name"):
    List(
      "Mar\"cel <a@b.co>",
      "Marcel <x> <a@b.co>",
      "\"Marcel\" Team\" <a@b.co>",
      "\"Marcel \\\" <a@b.co>"
    ).foreach(raw =>
      assertEquals(parsedParts(raw), Left(MailboxParseError.MalformedDisplayName), raw)
    )

  test("headerValue is the bare address when there is no display name"):
    assertEquals(
      Mailbox.addressOnly(Email.unsafe("noreply@getmarcel.app")).headerValue,
      "noreply@getmarcel.app"
    )

  test("headerValue keeps a plain display name unquoted"):
    assertEquals(
      Mailbox.parse("Marcel <noreply@getmarcel.app>").map(_.headerValue),
      Right("Marcel <noreply@getmarcel.app>")
    )
    assertEquals(
      Mailbox.parse("José da Silva <jose@acme.com>").map(_.headerValue),
      Right("José da Silva <jose@acme.com>")
    )

  test("headerValue quotes and escapes a display name holding RFC 5322 specials"):
    assertEquals(
      Mailbox.parse("Acme Inc. <billing@acme.com>").map(_.headerValue),
      Right("\"Acme Inc.\" <billing@acme.com>")
    )
    assertEquals(
      Mailbox.parse("\"Say \\\"hi\\\"\" <a@b.co>").map(_.headerValue),
      Right("\"Say \\\"hi\\\"\" <a@b.co>")
    )

  test("parse reads back every headerValue it renders"):
    List(
      "noreply@getmarcel.app",
      "Marcel <noreply@getmarcel.app>",
      "\"Acme, Inc.\" <billing@acme.com>",
      "\"Back \\\\ slash \\\"quoted\\\"\" <a@b.co>",
      "support@acme.com <support@acme.com>"
    ).foreach: raw =>
      val mailbox = Mailbox.parse(raw).getOrElse(fail(s"expected $raw to parse"))
      assertEquals(Mailbox.parse(mailbox.headerValue), Right(mailbox), raw)

  test("named renders a display name and quotes it when it holds specials"):
    val address = Email.unsafe("noreply@getmarcel.app")
    assertEquals(Mailbox.named(address, "Salon").headerValue, "Salon <noreply@getmarcel.app>")
    assertEquals(
      Mailbox.named(address, "Ana, Ltda.").headerValue,
      "\"Ana, Ltda.\" <noreply@getmarcel.app>"
    )
    assertEquals(
      Mailbox.named(address, "Say \"hi\"").headerValue,
      "\"Say \\\"hi\\\"\" <noreply@getmarcel.app>"
    )

  test("named drops a blank name and neutralizes control characters"):
    val address = Email.unsafe("noreply@getmarcel.app")
    assertEquals(Mailbox.named(address, " \t ").headerValue, "noreply@getmarcel.app")
    assertEquals(Mailbox.named(address, "A\r\nB").displayName, Some("A  B"))
