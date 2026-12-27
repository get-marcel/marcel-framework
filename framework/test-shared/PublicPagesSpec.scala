package marcel.test

import app.Copy
import io.circe.syntax.*
import marcel.codec.MarcelCodec
import marcel.core.*
import marcel.entity.*
import marcel.i18n.{Message, Messages}
import marcel.policy.RowKey
import marcel.routes.*
import munit.FunSuite

import java.time.Instant

object PublicPagesFixture:
  final case class Recipe(
      id: RefTo[Recipe],
      createdAt: Instant,
      updatedAt: Instant,
      name: String,
      summary: String
  ) extends Entity[Recipe] derives MarcelCodec, MarcelEntity
  object Recipe extends MarcelEntityCompanion[Recipe]

  val entityDef: EntityDef[Recipe] = summon[EntityDef[Recipe]]

  def rowsOf(recipes: Recipe*): RawDb =
    Map(entityDef.name -> recipes.map(row => row.id.toRef -> row.asJson.asObject.get.toMap).toMap)

  def recipe(id: String, name: String, summary: String = "Quick"): Recipe =
    Recipe(RefTo(id), Instant.EPOCH, Instant.EPOCH, name, summary)

  object Paths:
    transparent inline def home = "/"
    transparent inline def recipe = "/recipes" / arg[RefTo[Recipe]]
    transparent inline def shown = "/shown" / entity[Recipe]
    transparent inline def year = "/years" / arg[Int]
    transparent inline def pair = "/pairs" / arg[RefTo[Recipe]] / arg[Int]
    transparent inline def triple = "/triples" / arg[Int] / arg[RefTo[Recipe]] / arg[Int]

  val pages: PublicPages = PublicPages(
    DescribedPage(Paths.home)(PageInfo(Message(Copy.greeting, "name" -> "Ana"), "All recipes")),
    DescribedPage(Paths.recipe)(recipe => PageInfo(recipe.name, recipe.summary)),
    DescribedPage(Paths.shown)(recipe => PageInfo(s"Shown ${recipe.name}", recipe.summary)),
    DescribedPage(Paths.year)(year => PageInfo(s"Year $year", "Recipes of a year")),
    DescribedPage(Paths.pair)((recipe, page) => PageInfo(s"${recipe.name} $page", "")),
    DescribedPage(Paths.triple)((first, recipe, last) =>
      PageInfo(s"$first ${recipe.name} $last", "")
    )
  )

class PublicPagesSpec extends FunSuite:
  import PublicPagesFixture.*

  private val rows = rowsOf(recipe("r1", "Bread"))

  private def titleAt(url: String): Option[String] =
    pages.visit(url).flatMap(_.infoFrom(rows)).flatMap(_.titleIn(Messages.source))

  private def descriptionOf(text: String): Option[String] =
    PageInfo("Title", text).descriptionIn(Messages.source)

  test("each address describes its page from its URL params and the rows they name"):
    assertEquals(
      List("/", "/recipes/r1", "/shown/r1", "/years/2026", "/pairs/r1/3", "/triples/1/r1/2")
        .map(titleAt),
      List("Hello, Ana!", "Bread", "Shown Bread", "Year 2026", "Bread 3", "1 Bread 2").map(Some(_))
    )

  test("a visit names only the rows the page needs"):
    assertEquals(
      pages.visit("/pairs/r1/3").map(_.rowKeys),
      Some(Set(RowKey(entityDef.name, Ref("r1"))))
    )
    assertEquals(pages.visit("/years/2026").map(_.rowKeys), Some(Set.empty[RowKey]))

  test("a page whose row is missing has no description of itself"):
    assertEquals(pages.visit("/recipes/gone").map(_.infoFrom(rows)), Some(None))

  test("an undeclared or malformed URL is no public page"):
    assertEquals(List("/other", "/years/soon", "/recipes").flatMap(pages.visit), Nil)

  test("the path is canonical whatever the query, fragment or slashes of the URL"):
    assertEquals(
      List("./recipes/r1?from=x#top", "/recipes//r1/").map(pages.visit(_).map(_.path)),
      List.fill(2)(Some("/recipes/r1"))
    )

  test("fixed pages and single-row pages are listed, one path per row"):
    assertEquals(
      pages.pages.flatMap(_.listedPaths(_ => List(Ref("a"), Ref("b")))),
      List("/", "/recipes/a", "/recipes/b", "/shown/a", "/shown/b")
    )

  test("whitespace collapses, and blank text counts as absent"):
    assertEquals(descriptionOf("  two\n\n words "), Some("two words"))
    assertEquals(descriptionOf(" \n "), None)
    assertEquals(PageInfo("  ", "x").titleIn(Messages.source), None)

  test("a long description is cut at a word, within 300 characters"):
    val shortened = descriptionOf("word " * 100).get
    assertEquals(shortened, List.fill(59)("word").mkString(" ") + "…")
    assertEquals(descriptionOf("x" * 300), Some("x" * 300))
    assertEquals(descriptionOf("x" * 301), Some("x" * 299 + "…"))
    assertEquals(descriptionOf("x" * 298 + "😀" + "x" * 9), Some("x" * 298 + "…"))

  test("an address the app server owns is refused"):
    val refusal = intercept[IllegalArgumentException](
      PublicPages(DescribedPage("/auth/welcome")(PageInfo("Title", "Text")))
    )
    assert(refusal.getMessage.contains("/auth"), refusal.getMessage)
