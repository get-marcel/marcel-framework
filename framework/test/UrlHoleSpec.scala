package marcel.test

import java.time.Instant

import io.circe.Json
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.routes.*
import munit.FunSuite

class UrlHoleSpec extends FunSuite:

  case class Widget(
      id: RefTo[Widget],
      createdAt: Instant,
      updatedAt: Instant,
      name: String
  ) extends Entity[Widget] derives MarcelCodec, MarcelEntity

  enum Shelf derives EnumCodec:
    case Front, Back

  private val widgetDef: EntityDef[Widget] = MarcelEntity.of[Widget]

  private val widgetRef: RefTo[Widget] = RefTo[Widget]("0196f3a2-aaaa-bbbb-cccc-000000000001")

  private val emptyDb: RawDb = Map.empty

  private val dbWithWidget: RawDb =
    Map(
      widgetDef.name -> Map(
        widgetRef.toRef -> Map(
          "id" -> Json.fromString(widgetRef.value),
          "createdAt" -> Json.fromLong(1L),
          "updatedAt" -> Json.fromLong(1L),
          "name" -> Json.fromString("Sprocket")
        )
      )
    )

  /** A seeded row whose stored shape no longer matches the entity (missing `name`): `RawDb.find`
    * reports the decode failure and answers `None`, so the hole must treat it as absent.
    */
  private val dbWithUndecodableWidget: RawDb =
    Map(
      widgetDef.name -> Map(
        widgetRef.toRef -> Map(
          "id" -> Json.fromString(widgetRef.value),
          "createdAt" -> Json.fromLong(1L),
          "updatedAt" -> Json.fromLong(1L)
        )
      )
    )

  // UrlSeg.lits — the literal-segment splitter every pattern starts from

  test("lits: a multi-segment path becomes one Lit per non-empty segment, in order"):
    assertEquals(
      UrlSeg.lits("/admin/reports"),
      List(UrlSeg.Lit("admin"), UrlSeg.Lit("reports"))
    )

  test("lits: the root path carries no literal segments"):
    assertEquals(UrlSeg.lits("/"), Nil)

  test("lits: the empty path carries no literal segments"):
    assertEquals(UrlSeg.lits(""), Nil)

  test("lits: a path without a leading slash yields the same segments as one with it"):
    assertEquals(UrlSeg.lits("items"), UrlSeg.lits("/items"))

  test("lits: repeated and trailing slashes collapse instead of producing empty literals"):
    assertEquals(
      UrlSeg.lits("//items///archived/"),
      List(UrlSeg.Lit("items"), UrlSeg.Lit("archived"))
    )

  // PlainHole — parseOut delegates to the UrlArg codec; resolveIn/stillPresent are total

  private val intHole: PlainHole[Int] = new PlainHole(summon[UrlArg[Int]])
  private val stringHole: PlainHole[String] = new PlainHole(summon[UrlArg[String]])
  private val shelfHole: PlainHole[Shelf] = new PlainHole(summon[UrlArg[Shelf]])

  test("PlainHole.parseOut: a well-formed Int segment parses to the value"):
    assertEquals(intHole.parseOut("2026"), Some(2026))

  test("PlainHole.parseOut: a negative Int segment parses (the sign is part of the literal)"):
    assertEquals(intHole.parseOut("-7"), Some(-7))

  test("PlainHole.parseOut: a non-numeric segment does not parse, so the route cannot match"):
    assertEquals(intHole.parseOut("notayear"), None)

  test("PlainHole.parseOut: an empty Int segment does not parse"):
    assertEquals(intHole.parseOut(""), None)

  test("PlainHole.parseOut: a String segment is percent-decoded"):
    assertEquals(
      stringHole.parseOut("hello%20world%20%26%20friends"),
      Some("hello world & friends")
    )

  test("PlainHole.parseOut: a malformed percent-escape yields None instead of throwing"):
    assertEquals(stringHole.parseOut("%zz"), None)

  test("PlainHole.parseOut: an empty String segment parses to the empty string"):
    // Distinct from EntityHole, which rejects the empty segment — a String arg may legitimately be
    // empty, and `matchValues` already rejects the wrong segment COUNT.
    assertEquals(stringHole.parseOut(""), Some(""))

  test("PlainHole.parseOut: an enum segment parses by case name"):
    assertEquals(shelfHole.parseOut("Back"), Some(Shelf.Back))

  test("PlainHole.parseOut: an unknown enum case name does not parse"):
    assertEquals(shelfHole.parseOut("Sideways"), None)

  test("PlainHole.parseOut: enum case names are case-sensitive"):
    assertEquals(shelfHole.parseOut("back"), None)

  test("PlainHole.resolveIn: the builder-side value is the parsed value itself, on any db"):
    assertEquals(intHole.resolveIn(2026, emptyDb), Right(2026))
    assertEquals(intHole.resolveIn(2026, dbWithWidget), Right(2026))

  test("PlainHole.resolveIn: a plain arg never reports Missing, so `.onMissing` never fires"):
    assertEquals(stringHole.resolveIn("anything", emptyDb), Right("anything"))

  test("PlainHole.stillPresent: a plain arg is always present (nothing can be deleted)"):
    assertEquals(intHole.stillPresent(2026, emptyDb), true)
    assertEquals(shelfHole.stillPresent(Shelf.Front, emptyDb), true)

  test("PlainHole.show: rendering is the codec's, and String is percent-encoded back"):
    assertEquals(intHole.show(2026), "2026")
    assertEquals(shelfHole.show(Shelf.Front), "Front")
    assertEquals(stringHole.show("hello world"), "hello%20world")

  test("PlainHole: parseOut inverts show for a String carrying reserved characters"):
    val original = "a/b?c=d&e"
    assertEquals(stringHole.parseOut(stringHole.show(original)), Some(original))

  // EntityHole — parseOut only shapes the ref; resolution against the db is resolveIn's job

  private val widgetHole: EntityHole[Widget] = new EntityHole(widgetDef)

  test("EntityHole.parseOut: any non-empty segment becomes a ref, resolvable or not"):
    // Shape only: an unknown ref must still MATCH the route so it can land on `.onMissing`,
    // instead of falling through to the next route or to the 404.
    assertEquals(widgetHole.parseOut("never-seeded"), Some(RefTo[Widget]("never-seeded")))

  test("EntityHole.parseOut: an empty segment is not a ref"):
    assertEquals(widgetHole.parseOut(""), None)

  test("EntityHole.resolveIn: a seeded ref hydrates the row for the page builder"):
    assertEquals(
      widgetHole.resolveIn(widgetRef, dbWithWidget).map(_.name),
      Right("Sprocket")
    )

  test("EntityHole.resolveIn: an unseeded ref is Missing, not a match failure"):
    assertEquals(widgetHole.resolveIn(widgetRef, emptyDb), Left(()))

  test("EntityHole.resolveIn: a row that no longer decodes is Missing, like an absent row"):
    assertEquals(widgetHole.resolveIn(widgetRef, dbWithUndecodableWidget), Left(()))

  test("EntityHole.stillPresent: true while the row is seeded"):
    assertEquals(widgetHole.stillPresent(widgetRef, dbWithWidget), true)

  test("EntityHole.stillPresent: false once the row is gone (deleted while viewing)"):
    assertEquals(widgetHole.stillPresent(widgetRef, emptyDb), false)

  test("EntityHole.stillPresent: false when the row exists but no longer decodes"):
    assertEquals(widgetHole.stillPresent(widgetRef, dbWithUndecodableWidget), false)

  test("EntityHole.stillPresent: false for a ref of a different entity's row"):
    val otherEntity: RawDb =
      Map(EntityName("gadget") -> Map(widgetRef.toRef -> Map("id" -> Json.fromString("x"))))
    assertEquals(widgetHole.stillPresent(widgetRef, otherEntity), false)

  test("EntityHole.show: the URL carries the raw ref value, unencoded"):
    assertEquals(widgetHole.show(widgetRef), widgetRef.value)
