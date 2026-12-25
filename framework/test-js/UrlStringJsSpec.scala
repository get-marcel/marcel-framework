package marcel.test

import marcel.values.*
import munit.FunSuite

class UrlStringJsSpec extends FunSuite:

  test("the browser's UTS #46 refuses hosts that the JVM's IDNA2003 accepts"):
    List(
      "https://a\u200Db.com",
      "https://a\u3164b.com",
      "https://\u0301a.com",
      "https://a.\u0301b.com",
      "https://a\u3002\u0301b.com",
      "https://a\uFF0E\u0301b.com",
      "https://a\uFF61\u0301b.com",
      "https://\u00AD\u0301a.com",
      "https://xn--zz.com",
      "https://xn--b-wbb.com",
      "https://xn--b-pib.com"
    ).foreach(url =>
      assertEquals(UrlString.parse(url), Left(DomainPrimitiveFailure.InvalidUrl), url)
    )

  test("the literal constructor accepts an internationalized host on Scala.js"):
    assertEquals(UrlString("https://m\u00FCller.de").value, "https://m\u00FCller.de")

  test("a literal that compiled is kept on Scala.js even where the browser refuses it"):
    assertEquals(UrlString("https://a\u200Db.com").value, "https://a\u200Db.com")
