package marcel.test

import marcel.server.*
import marcel.i18n.Messages
import munit.FunSuite

class ClientFacingErrorsSpec extends FunSuite:

  private val leakedText = "s3://marcel-events/secret-key-material"

  test("the generic internal error carries the fixed public message, not a throwable's"):
    assertEquals(ClientFacingErrors.internalError.code, "INTERNAL_ERROR")
    assertEquals(
      ClientFacingErrors.internalError.message,
      Messages.source(ClientFacingErrors.PublicMessage)
    )

  test("the public message is a framework string, so a 500 speaks the app's language"):
    FrameworkCatalog.assertRenders(
      ClientFacingErrors.PublicMessage,
      "Something went wrong on the server.",
      "Algo deu errado no servidor."
    )

  test("describe renders class and message for the log"):
    assertEquals(
      ClientFacingErrors.describe(new IllegalStateException(leakedText)),
      s"IllegalStateException: $leakedText"
    )

  test("describe names a null message rather than rendering 'null'"):
    assertEquals(
      ClientFacingErrors.describe(new RuntimeException()),
      "RuntimeException: (no message)"
    )

  test("describe uses the SIMPLE class name, not the package-qualified one"):
    val described = ClientFacingErrors.describe(new java.io.IOException("disk"))
    assertEquals(described, "IOException: disk")
    assert(!described.contains("java.io"), described)

  test("describe keeps an empty message as empty rather than calling it absent"):
    assertEquals(ClientFacingErrors.describe(new RuntimeException("")), "RuntimeException: ")

  test("the public message names nothing about any failure"):
    // The message is fixed precisely so it cannot vary with server state; assert it is inert.
    val message = Messages.source(ClientFacingErrors.PublicMessage)
    assert(!message.contains("Exception"), message)
    assert(!message.contains("/"), message)
    assert(message.nonEmpty)
