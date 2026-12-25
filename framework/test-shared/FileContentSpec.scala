package marcel.test

import io.circe.{Decoder, Encoder}
import io.circe.parser.decode
import marcel.codec.*
import marcel.forms.*
import marcel.schema.*
import marcel.i18n.Locale
import munit.FunSuite

class FileContentSpec extends FunSuite:
  final case class Files(file: FileContent, optionalFile: Option[FileContent]) derives MarcelCodec

  private val binary =
    FileContent("résumé.bin", Some("application/octet-stream"), Vector[Byte](-128, -1, 0, 1, 127))

  test("content equality and hash compare complete immutable values, including binary bytes"):
    val same =
      FileContent("résumé.bin", Some("application/octet-stream"), Vector[Byte](-128, -1, 0, 1, 127))
    assertEquals(binary, same)
    assertEquals(binary.hashCode, same.hashCode)
    assertEquals(Set(binary, same).size, 1)
    assertNotEquals(binary, same.copy(bytes = Vector[Byte](-128, -1, 0, 1, 126)))
    assertNotEquals(binary, same.copy(fileName = "other.bin"))
    assertNotEquals(binary, same.copy(mediaType = None))

  test("the codec round-trips all bytes and metadata and emits base64 only at the wire"):
    val json = summon[Encoder[FileContent]].apply(binary).noSpaces
    assertEquals(
      json,
      """{"fileName":"résumé.bin","mediaType":"application/octet-stream","bytes":"gP8AAX8="}"""
    )
    assertEquals(decode[FileContent](json), Right(binary))
    assertEquals(decode[FileContent](json).map(_.hashCode), Right(binary.hashCode))

  test("empty bytes and absent media type are present content"):
    val empty = FileContent("empty.txt", None, Vector.empty)
    val json = summon[Encoder[FileContent]].apply(empty).noSpaces
    assertEquals(json, """{"fileName":"empty.txt","mediaType":null,"bytes":""}""")
    assertEquals(decode[FileContent](json), Right(empty))
    assertEquals(
      summon[Decoder[FileContent]].decodeJson(summon[Encoder[FileContent]].apply(binary)),
      Right(binary)
    )

  test("malformed external byte encodings fail instead of becoming empty content"):
    val malformed = """{"fileName":"bad.bin","mediaType":null,"bytes":"%%%"}"""
    assert(decode[FileContent](malformed).isLeft)
    assert(decode[FileContent]("""{"fileName":"bad.bin","mediaType":null,"bytes":[128]}""").isLeft)

  test("FileContent and optional FileContent use the normal typed form round-trip"):
    val empty = FileContent("empty.txt", None, Vector.empty)
    val form =
      FormHandle[Files](Locale.PtBr).setValue(_.file, binary).setValue(_.optionalFile, Some(empty))
    assertEquals(form.parse, Right(Files(binary, Some(empty))))
    assertEquals(form.setValue(_.optionalFile, None).parse, Right(Files(binary, None)))
    assertEquals(
      FormHandle[Files](Locale.En).parse.left.toOption.toList.flatten.map(_.code),
      List(ValidationCode.RequiredFieldMissing)
    )

  test("structured file failures map to their field and serialize as closed values"):
    val codes = List(
      FileInputError.Missing -> ValidationCode.RequiredFieldMissing,
      FileInputError.Reading -> ValidationCode.FileReading,
      FileInputError.Unreadable -> ValidationCode.FileUnreadable,
      FileInputError.TooMany -> ValidationCode.FileSingleRequired,
      FileInputError.InvalidContent -> ValidationCode.TypeMismatch
    )
    codes.foreach { case (error, code) =>
      assertEquals(error.atField("attachment"), ValidationError.Field("attachment", code))
    }
    assertEquals(decode[FileInputError]("\"Unreadable\""), Right(FileInputError.Unreadable))
