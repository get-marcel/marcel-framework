package marcel.test

import io.circe.Json
import io.circe.syntax.*
import marcel.server.RevisedBody
import marcel.sync.ContentRevision
import marcel.i18n.{Catalog, CatalogEntry, I18nPayload, Locale, StoredI18nPayload}
import munit.FunSuite

import java.security.MessageDigest

class ContentRevisionSpec extends FunSuite:

  private val emptySha256 = "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
  private val revisionA = ContentRevision.parse("a" * 64).get
  private val payload = I18nPayload(
    Locale.PtBr,
    Catalog(Locale.PtBr, Map("Save" -> CatalogEntry.Text("Salvar")), Map.empty)
  )

  test("a revision is the lowercase hex of a SHA-256 digest"):
    val digest = MessageDigest.getInstance("SHA-256").digest(Array.emptyByteArray)
    assertEquals(ContentRevision.fromSha256(digest).value, emptySha256)

  test("a digest of another length is a programmer error"):
    intercept[IllegalArgumentException](ContentRevision.fromSha256(Array.fill(16)(0.toByte)))

  test("parse accepts exactly 64 lowercase hex digits"):
    assertEquals(ContentRevision.parse(emptySha256).map(_.value), Some(emptySha256))
    assertEquals(ContentRevision.parse(emptySha256.toUpperCase), None)
    assertEquals(ContentRevision.parse(emptySha256.drop(1)), None)
    assertEquals(ContentRevision.parse(""), None)

  test("an entity tag yields its revision, strong or weak, only when quoted"):
    assertEquals(ContentRevision.fromEntityTag(s"\"$emptySha256\"").map(_.value), Some(emptySha256))
    assertEquals(
      ContentRevision.fromEntityTag(s"W/\"$emptySha256\"").map(_.value),
      Some(emptySha256)
    )
    assertEquals(ContentRevision.fromEntityTag(emptySha256), None)
    assertEquals(ContentRevision.fromEntityTag("\"stale\""), None)
    assertEquals(ContentRevision.fromEntityTag("\""), None)

  test("an entity tag keeps its revision under a proxy's content-coding suffix"):
    assertEquals(
      ContentRevision.fromEntityTag(s"\"$emptySha256-gzip\"").map(_.value),
      Some(emptySha256)
    )
    assertEquals(
      ContentRevision.fromEntityTag(s"W/\"$emptySha256-br\"").map(_.value),
      Some(emptySha256)
    )
    assertEquals(
      ContentRevision.fromEntityTag(s"\"$emptySha256-zstd\"").map(_.value),
      Some(emptySha256)
    )
    assertEquals(ContentRevision.fromEntityTag(s"\"$emptySha256-xyz\""), None)

  test("a revision encodes as its hex string and refuses anything else"):
    assertEquals(revisionA.asJson, Json.fromString("a" * 64))
    assertEquals(Json.fromString("a" * 64).as[ContentRevision], Right(revisionA))
    assert(Json.fromString("not-a-revision").as[ContentRevision].isLeft)

  test("a stored payload round-trips through its codec"):
    val stored = StoredI18nPayload(revisionA, payload)
    assertEquals(stored.asJson.as[StoredI18nPayload], Right(stored))

  test("a revised body keeps its text, named by the SHA-256 of its UTF-8 bytes"):
    val revised = RevisedBody.of("<p>Olá</p>")
    assertEquals(revised.body, "<p>Olá</p>")
    assertEquals(
      revised.revision.value,
      "c72697c85ed13cc854de3e289213cbf16ebd67f4c34bf700b7b9b0ef07fb9852"
    )
