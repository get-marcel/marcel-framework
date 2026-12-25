package marcel.test

import io.circe.Json
import marcel.codec.*
import marcel.values.*
import munit.FunSuite

case class UrlMirror(url: UrlString) derives MarcelCodec

case class UrlSiteBody(website: UrlString, mirrors: List[UrlString], primary: UrlMirror)
    derives MarcelCodec

class UrlStringSpec extends FunSuite:

  private def siteBody(website: String, mirror: String, primary: String): Json =
    Json.obj(
      "website" -> Json.fromString(website),
      "mirrors" -> Json.arr(Json.fromString(mirror)),
      "primary" -> Json.obj("url" -> Json.fromString(primary))
    )

  private val unusableSiteBodies = List(
    "top-level field" -> siteBody("https://.", "https://a.com", "https://b.com"),
    "list element" -> siteBody("https://a.com", "https://.", "https://b.com"),
    "nested field" -> siteBody("https://a.com", "https://b.com", "https://.")
  )

  test("the JVM's IDNA2003 accepts hosts that the browser's UTS #46 refuses"):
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
    ).foreach(url => assertEquals(UrlString.parse(url).map(_.value), Right(url), url))

  test("decoding accepts usable URLs at every depth"):
    assert(siteBody("https://a.com", "https://b.com", "https://c.com").as[UrlSiteBody].isRight)

  test("decoding rejects an unusable URL at any depth"):
    unusableSiteBodies.foreach { case (position, body) =>
      assert(body.as[UrlSiteBody].isLeft, position)
    }

  test("the literal constructor rejects a URL without a usable host or port"):
    val emptyHost = compiletime.testing.typeCheckErrors("""UrlString("https://.")""")
    assertEquals(
      emptyHost.map(_.message),
      List(
        "\"https://.\" is not an absolute http(s) URL. For a page of this app use AppRoutes.table.urlFor[Page.X]"
      )
    )
    val badPort = compiletime.testing.typeCheckErrors("""UrlString("https://example.com:bad")""")
    assertEquals(
      badPort.map(_.message),
      List(
        "\"https://example.com:bad\" is not an absolute http(s) URL. For a page of this app use AppRoutes.table.urlFor[Page.X]"
      )
    )
    val emptyLabel = compiletime.testing.typeCheckErrors("""UrlString("https://a..b")""")
    assert(
      emptyLabel.exists(_.message.contains("is not an absolute http(s) URL")),
      emptyLabel.map(_.message)
    )
