package marcel.test

import io.circe.{Decoder, Json}
import marcel.forms.*
import marcel.values.*
import munit.FunSuite

class UrlStringParseSpec extends FunSuite:
  private val usableUrls: List[String] = List(
    "https://example.com",
    "https://site.com.br/x",
    "http://a.b/path?q=1#top",
    "HTTPS://Example.COM",
    "https://wa.me/5511999999999",
    "https://sub.example.co.uk:8080/x",
    "https://example.com:1",
    "https://example.com:65535/",
    "https://example.com:080",
    "https://example.com:",
    "http://192.168.0.1",
    "http://255.255.255.255:443/a",
    "https://xn--mller-kva.de",
    "https://m\u00FCller.de",
    "https://a\u00E7a\u00ED.com.br",
    "https://\u4F8B\u3048.\u30C6\u30B9\u30C8",
    "https://\u4F8B\u3048\u3002\u30C6\u30B9\u30C8",
    "https://\u043F\u0440\u0438\u043C\u0435\u0440.\u0440\u0444",
    "https://\u05E9\u05DC\u05D5\u05DD.co.il",
    "https://stra\u00DFe.de",
    "https://\uFF45xample.com",
    "https://a\u2603b.com",
    "https://\uD83D\uDE00.com",
    "https://a\u0301b.com",
    "https://a-b.c",
    "https://ab--cd.com",
    "https://123.com",
    "https://1.2.3.4.com",
    "https://0x1.com",
    "https://a.0xg",
    "https://example.com?x=1",
    "https://example.com#frag",
    "https://example.com/caf\u00A0e",
    "https://example.com/a|b?q[]=1",
    "https://example.com/%zz",
    s"https://${"a" * 63}.com"
  )

  private val unusableUrls: List[String] = List(
    "https://.",
    "https://",
    "https://site,com.br",
    "https://example.com:bad",
    "https://example.com:0",
    "https://example.com:65536",
    "https://example.com:-1",
    "https://example.com:+80",
    "https://example.com:80:90",
    "https://a..b",
    "https://.com",
    "https://example.com.",
    "https://localhost",
    "https://example",
    "https://-a.com",
    "https://a-.com",
    s"https://${"a" * 64}.com",
    "https://a\uFF0Fb.com",
    "https://a.0x1",
    "https://a.0X1F",
    "https://a.0x",
    "https://a.123",
    "https:example.com",
    "https:/example.com",
    "https:\\\\example.com",
    "https://example.com\\x",
    "ftp://x.com",
    "http\u017F://example.com",
    "example.com",
    "//example.com",
    "https://user@x.com",
    "https://@x.com",
    "https://ex_ample.com",
    "https://exa%41mple.com",
    "https://1.2.3.999",
    "https://01.2.3.4",
    "https://1.2.3",
    "https://0x7f.0.0.1",
    "https://\uFF11.\uFF12.\uFF13.\uFF14",
    "https://[::1]/",
    "https://exa mple.com",
    "https://a\u00A0b.com",
    "https://a\u3000b.com",
    "https://example.com\u2028",
    "https://example.com/a b",
    "https://example.com/a\u2003b",
    "https://example.com/a\u0001b",
    "https://example.com/a\u0085b",
    "https://" + "a" * 10_000 + ".com",
    "https://" + "a." * 5_000 + "com",
    ""
  )

  test("parse accepts an absolute http(s) URL a browser can open"):
    usableUrls.foreach(url => assertEquals(UrlString.parse(url).map(_.value), Right(url), url))

  test("parse rejects a URL without a usable host, port, scheme or path"):
    (unusableUrls :+ null).foreach(url =>
      assertEquals(
        UrlString.parse(url),
        Left(DomainPrimitiveFailure.InvalidUrl),
        String.valueOf(url).take(80)
      )
    )

  test("parse trims surrounding whitespace and control characters and nothing else"):
    assertEquals(
      UrlString.parse(" \u0001https://Example.com/Docs\n").map(_.value),
      Right("https://Example.com/Docs")
    )

  test("parse keeps the host as written instead of its ASCII form"):
    assertEquals(
      UrlString.parse("https://M\u00FCller.de").map(_.value),
      Right("https://M\u00FCller.de")
    )

  test("decoding applies the same rule as parse"):
    (usableUrls ++ unusableUrls).foreach { url =>
      val decoded = Decoder[UrlString].decodeJson(Json.fromString(url))
      assertEquals(decoded.toOption, UrlString.parse(url).toOption, url.take(80))
    }

  test("the Url form constraint applies the parse rule"):
    usableUrls.foreach(url =>
      assertEquals(
        FieldConstraint.validateOne("website", Json.fromString(url), FieldConstraint.Url),
        None,
        url
      )
    )
    unusableUrls.foreach(url =>
      assertEquals(
        FieldConstraint
          .validateOne("website", Json.fromString(url), FieldConstraint.Url)
          .map(_.code.value),
        Some(UrlString.Code),
        url.take(80)
      )
    )
