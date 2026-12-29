package marcel.test

import marcel.core.EntityName
import marcel.runtime.db.{Digest, FrameworkRows}

import munit.FunSuite

class FrameworkRowsSpec extends FunSuite:
  private def rows(javaVersion: Int, samples: (String, String)*): FrameworkRows =
    FrameworkRows(
      javaVersion,
      samples.map((name, stored) => EntityName(name) -> Digest.of[Digest.Rows](stored)).toMap
    )

  private val earlier = rows(25, "text" -> "1", "number" -> "1")

  test("tables stay while every sample they were computed with is stored alike"):
    assert(earlier.canGoOnFrom(earlier))
    assert(rows(25, "text" -> "1", "number" -> "1", "new" -> "1").canGoOnFrom(earlier))

  test("a sample stored otherwise, a missing one or another Java version gives other tables"):
    assert(!rows(25, "text" -> "2", "number" -> "1").canGoOnFrom(earlier))
    assert(!rows(25, "text" -> "1").canGoOnFrom(earlier))
    assert(!rows(26, "text" -> "1", "number" -> "1").canGoOnFrom(earlier))

  test("the framework ships its samples"):
    assertEquals(FrameworkRows.ofThisJvm.javaVersion, Runtime.version.feature)
    assert(FrameworkRows.ofThisJvm.samples.nonEmpty)
