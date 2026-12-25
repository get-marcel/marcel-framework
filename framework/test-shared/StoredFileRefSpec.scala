package marcel.test

import io.circe.Json
import io.circe.parser.decode
import io.circe.syntax.*
import java.time.Instant
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import munit.FunSuite

class StoredFileRefSpec extends FunSuite:
  case class Attachment(
      id: RefTo[Attachment],
      createdAt: Instant,
      updatedAt: Instant,
      document: StoredFileRef,
      preview: Option[StoredFileRef]
  ) extends Entity[Attachment] derives MarcelCodec, MarcelEntity

  test("a reference is stored as its key and decodes back to the same reference"):
    val decoded = decode[StoredFileRef]("\"0198a0a0-0000-7000-8000-000000000001\"")
    assertEquals(decoded.map(_.asJson.noSpaces), Right("\"0198a0a0-0000-7000-8000-000000000001\""))

  test("a path an existing app already stored decodes as a reference to that file"):
    List("avatars/profile 7.png", " receipt.pdf", "notes ").foreach { key =>
      val encoded = Json.fromString(key).noSpaces
      assertEquals(decode[StoredFileRef](encoded).map(_.asJson.noSpaces), Right(encoded))
    }

  test("a key that is not a normalized relative path is refused"):
    val refused = List(
      "",
      "/avatars/a.png",
      "avatars/",
      "avatars//a.png",
      "avatars/./a.png",
      "avatars/../a.png",
      "..",
      "avatars\\a.png"
    )
    refused.foreach(key =>
      assert(decode[StoredFileRef](Json.fromString(key).noSpaces).isLeft, s"accepted '$key'")
    )

  test("an entity's file fields round-trip through its codec"):
    val json =
      """{"id":"a1","createdAt":1,"updatedAt":2,"document":"docs/a.pdf","preview":null}"""
    val decoded = decode[Attachment](json)
    assertEquals(decoded.map(_.asJson.noSpaces), Right(json))
    val withPreview =
      """{"id":"a1","createdAt":1,"updatedAt":2,"document":"docs/a.pdf","preview":"docs/a.png"}"""
    assertEquals(decode[Attachment](withPreview).map(_.asJson.noSpaces), Right(withPreview))
