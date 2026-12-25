package marcel.test

import io.circe.parser.decode
import marcel.entity.StoredFileRef
import munit.FunSuite

class StoredFileRefUrlSpec extends FunSuite:
  test("a reference yields its app-relative served URL, each segment percent-encoded"):
    val file = decode[StoredFileRef]("\"receipts/maio 2026/nota fiscal#1.pdf\"")
      .getOrElse(fail("expected a stored file key"))
    assertEquals(file.url, "__marcel/files/content/receipts/maio%202026/nota%20fiscal%231.pdf")
