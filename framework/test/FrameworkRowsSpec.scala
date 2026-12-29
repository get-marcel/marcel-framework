package marcel.test

import marcel.core.EntityName
import marcel.runtime.db.FrameworkRows.SampleDigests
import marcel.runtime.db.{Digest, FrameworkRows}

import munit.FunSuite

class FrameworkRowsSpec extends FunSuite:
  private def digest(stored: String): Digest[Digest.Rows] = Digest.of(stored)

  private def rows(javaVersion: Int, samples: (String, SampleDigests)*): FrameworkRows =
    FrameworkRows(javaVersion, samples.map((name, sample) => EntityName(name) -> sample).toMap)

  private def unchanged(stored: String): SampleDigests =
    SampleDigests(digest(stored), digest(stored))

  private def changed(first: String, current: String): SampleDigests =
    SampleDigests(digest(first), digest(current))

  private val text = "text" -> unchanged("1")
  private val earlier = rows(25, text, "number" -> changed("1", "2"))

  test("tables stay while every sample they were computed with is stored alike"):
    assert(earlier.canGoOnFrom(earlier))
    assert(rows(25, text, "number" -> changed("0", "2")).canGoOnFrom(earlier))
    assert(!rows(25, text, "number" -> changed("1", "3")).canGoOnFrom(earlier))
    assert(!rows(25, text, "number" -> changed("2", "1")).canGoOnFrom(earlier))
    assert(!rows(25, text).canGoOnFrom(earlier))
    assert(!rows(26, text, "number" -> changed("1", "2")).canGoOnFrom(earlier))

  test("a release that skips the one with a new sample sees whether the sample changed since"):
    val first = rows(25, text)
    val second = rows(25, text, "new" -> unchanged("1"))
    val third = rows(25, text, "new" -> changed("1", "2"))
    assert(second.canGoOnFrom(first))
    assert(!third.canGoOnFrom(second))
    assert(!third.canGoOnFrom(first))

  test("samples are read in the form of samples.json"):
    val (first, current) = (digest("1").text, digest("2").text)
    assertEquals(
      FrameworkRows.digestsIn(s"""{"text":{"first":"$first","current":"$current"}}"""),
      Right(Map(EntityName("text") -> changed("1", "2")))
    )
    assert(FrameworkRows.digestsIn(s"""{"text":"$first"}""").isLeft)
