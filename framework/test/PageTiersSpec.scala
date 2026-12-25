package marcel.test

import marcel.policy.*
import munit.FunSuite

/** `PageTiers.derived[Page]` contract: every Page case declares exactly one auth tier marker
  * (`PublicPage` / `AuthedPage`), validated at compile time. Also pins the typestate property the
  * Tyrian shell relies on: a match on `Page & AuthedPage` is exhaustive over just the authed cases
  * — this file compiles under `-Wconf:any:error`, so a spurious "match may not be exhaustive" on
  * the intersection would fail the build.
  */
class PageTiersSpec extends FunSuite:

  enum GoodPage:
    case Home(n: Int) extends GoodPage, PublicPage
    case About extends GoodPage, PublicPage
    case Board(name: String) extends GoodPage, AuthedPage
    case Settings(id: Long) extends GoodPage, AuthedPage

  test("derived classifies parameterized and parameterless cases by marker"):
    val tiers = PageTiers.derived[GoodPage]
    assert(!tiers.isAuthed(GoodPage.Home(1)))
    assert(!tiers.isAuthed(GoodPage.About))
    assert(tiers.isAuthed(GoodPage.Board("b")))
    assert(tiers.isAuthed(GoodPage.Settings(7L)))

  test("a match on Page & AuthedPage needs only the authed arms (warnings are errors)"):
    def label(p: GoodPage & AuthedPage): String = p match
      case GoodPage.Board(name) => name
      case GoodPage.Settings(id) => id.toString
    assertEquals(label(GoodPage.Board("b")), "b")
    assertEquals(label(GoodPage.Settings(7L)), "7")

  test("a case with no tier marker fails compilation"):
    val errors = compiletime.testing.typeCheckErrors(
      """enum NoTierPage:
  case Home(n: Int) extends NoTierPage, marcel.policy.PublicPage
  case Oops(n: Int)
marcel.policy.PageTiers.derived[NoTierPage]"""
    )
    assert(errors.nonEmpty, "expected a compile error for the undeclared case")
    assert(
      errors.exists(e => e.message.contains("Oops") && e.message.contains("auth tier")),
      errors.map(_.message).mkString("\n")
    )

  test("a case with both tier markers fails compilation"):
    val errors = compiletime.testing.typeCheckErrors(
      """enum BothPage:
  case Home(n: Int) extends BothPage, marcel.policy.PublicPage, marcel.policy.AuthedPage
marcel.policy.PageTiers.derived[BothPage]"""
    )
    assert(errors.nonEmpty, "expected a compile error for the double-marked case")
    assert(
      errors.exists(_.message.contains("both")),
      errors.map(_.message).mkString("\n")
    )

  test("a non-sealed type fails compilation"):
    val errors = compiletime.testing.typeCheckErrors(
      """marcel.policy.PageTiers.derived[String]"""
    )
    assert(errors.nonEmpty, "expected a compile error for a non-sealed Page type")
