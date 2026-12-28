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

  def lookup(rows: RawDb)(key: RowKey): Option[EntityInstance] =
    rows.get(key.entity).flatMap(_.get(key.ref))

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
    pages.visit(url).flatMap(_.infoFrom(lookup(rows))).flatMap(_.titleIn(Messages.source))

  private def descriptionOf(text: String): Option[String] =
    PageInfo("Title", text).descriptionIn(Messages.source)

  test("each address describes its page from its URL params and the rows they name"):
    assertEquals(
      List("/", "/recipes/r1", "/shown/r1", "/years/2026", "/pairs/r1/3", "/triples/1/r1/2")
        .map(titleAt),
      List("Hello, Ana!", "Bread", "Shown Bread", "Year 2026", "Bread 3", "1 Bread 2").map(Some(_))
    )

  test("a page reads only the rows its URL names"):
    def keysRead(url: String): List[RowKey] =
      val keys = List.newBuilder[RowKey]
      val _ = pages
        .visit(url)
        .map(_.infoFrom { key =>
          keys += key
          lookup(rows)(key)
        })
      keys.result()
    assertEquals(keysRead("/pairs/r1/3"), List(RowKey(entityDef.name, Ref("r1"))))
    assertEquals(keysRead("/years/2026"), Nil)

  test("a page whose row is missing has no description of itself"):
    assertEquals(pages.visit("/recipes/gone").map(_.infoFrom(lookup(rows))), Some(None))

  test("an undeclared or malformed URL is no public page"):
    assertEquals(List("/other", "/years/soon", "/recipes").flatMap(pages.visit), Nil)

  test("the path is canonical whatever the query, fragment or slashes of the URL"):
    assertEquals(
      List("./recipes/r1?from=x#top", "/recipes//r1/").map(pages.visit(_).map(_.path)),
      List.fill(2)(Some("/recipes/r1"))
    )

  test("fixed pages and single-row pages are listed, one path per row"):
    assertEquals(
      pages.listedPaths(_ => List(Ref("a"), Ref("b"))),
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

  private val newRecipe = UndescribedPage("/recipes/new")
  private val anyRecipe = DescribedPage(Paths.recipe)(recipe => PageInfo(recipe.name, ""))

  test("an undescribed address keeps its URL from a later address that also fits it"):
    val declared = PublicPages(newRecipe, anyRecipe)
    assertEquals(declared.visit("/recipes/new").map(_.path), None)
    assertEquals(declared.visit("/recipes/r1").map(_.path), Some("/recipes/r1"))
    assertEquals(declared.listedPaths(_ => List(Ref("r1"))), List("/recipes/r1"))

  test("an address listed twice belongs to its first entry, in the sitemap too"):
    val declared = PublicPages(UndescribedPage(Paths.recipe), anyRecipe)
    assertEquals(declared.visit("/recipes/r1").map(_.path), None)
    assertEquals(declared.listedPaths(_ => List(Ref("r1"))), Nil)
    assertEquals(
      PublicPages(anyRecipe, UndescribedPage(Paths.recipe)).listedPaths(_ => List(Ref("r1"))),
      List("/recipes/r1")
    )

  test("an undescribed address takes one, two or three params"):
    val declared = PublicPages(
      UndescribedPage("/a" / arg[Int]),
      UndescribedPage("/a" / arg[Int] / arg[Int]),
      UndescribedPage("/a" / arg[Int] / arg[Int] / arg[Int]),
      DescribedPage("/a" / arg[String])(PageInfo(_, "")),
      DescribedPage("/a" / arg[String] / arg[String])((first, _) => PageInfo(first, "")),
      DescribedPage("/a" / arg[String] / arg[String] / arg[String])((first, _, _) =>
        PageInfo(first, "")
      )
    )
    assertEquals(
      List("/a/1", "/a/1/2", "/a/1/2/3", "/a/x", "/a/x/2", "/a/x/2/3")
        .filter(declared.visit(_).isDefined),
      List("/a/x", "/a/x/2", "/a/x/2/3")
    )

  test("a declaration that describes no page is empty"):
    assertEquals(
      List(PublicPages.none, PublicPages(newRecipe), PublicPages(anyRecipe)).map(_.isEmpty),
      List(true, true, false)
    )

  test("a static page is described and listed, and is the only kind that is static"):
    val terms = StaticPage("/termos-é")(PageInfo("Terms", "Our terms"))
    val declared = PublicPages(terms, newRecipe, anyRecipe)
    assertEquals(declared.staticPaths, List("/termos-%C3%A9"))
    assertEquals(
      List("./termos-%C3%A9/?from=x", "termos-é", "/recipes/new", "/recipes/r1", "/other")
        .map(declared.isStatic),
      List(true, true, false, false, false)
    )
    assertEquals(
      declared
        .visit("/termos-%C3%A9")
        .flatMap(_.infoFrom(_ => None))
        .flatMap(_.titleIn(Messages.source)),
      Some("Terms")
    )
    assertEquals(
      declared.listedPaths(_ => List(Ref("r1"))),
      List("/termos-%C3%A9", "/recipes/r1")
    )
    assertEquals(
      List(PublicPages(terms), PublicPages(newRecipe), declared)
        .map(pages => pages.isEmpty -> pages.hasAppPages),
      List(false -> false, true -> false, false -> true)
    )

  test("a URL opens its static page however its escapes are written"):
    val declared = PublicPages(
      StaticPage("/@school")(PageInfo("School", "")),
      StaticPage("/termos-é")(PageInfo("Terms", "")),
      newRecipe
    )
    assertEquals(
      List("/@school", "/%40school?x=1", "/termos-%c3%a9", "termos-é/", "/recipes/new", "/other")
        .map(declared.staticPathAt),
      List(
        Some("/%40school"),
        Some("/%40school"),
        Some("/termos-%C3%A9"),
        Some("/termos-%C3%A9"),
        None,
        None
      )
    )

  test("a static address links relative to the app's base"):
    assertEquals(
      List("/", "/about/us", "/termos-é").map(StaticUrl(_).href),
      List("./", "./about/us", "./termos-%C3%A9")
    )

  test("a literal address an earlier one takes is refused"):
    def refusal(entries: PublicPageEntry*): String =
      intercept[IllegalArgumentException](PublicPages(entries*)).getMessage
    val expected =
      "PublicPages: an earlier address takes /recipes/new. List /recipes/new before it."
    assertEquals(refusal(anyRecipe, newRecipe), expected)
    assertEquals(refusal(newRecipe, UndescribedPage("/recipes/new")), expected)

  test("an address the app server owns is refused"):
    val refusal = intercept[IllegalArgumentException](
      PublicPages(DescribedPage("/auth/welcome")(PageInfo("Title", "Text")))
    )
    assertEquals(
      refusal.getMessage,
      "PublicPages: an address cannot start with /auth, which the app server owns."
    )
