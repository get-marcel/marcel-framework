package marcel.test

import marcel.test.ScalaProbeCompiler.compile
import munit.FunSuite

class AppFileStorageSurfaceSpec extends FunSuite:

  private def compileApp(body: String) =
    compile(
      s"""package app
         |
         |import marcel.entity.StoredFileRef
         |import marcel.effects.*
         |
         |object Avatars:
         |$body
         |""".stripMargin
    )

  test("a handler reads a stored file and builds its URL from the reference"):
    val result = compileApp(
      """  def text(storage: FileStorage, receipt: StoredFileRef)(using
        |      ReadEffect
        |  ): Either[PortFailure[FileStorageError], String] =
        |    storage.readString_!(receipt)
        |  def link(storage: FileStorage, receipt: StoredFileRef): String = storage.url(receipt)""".stripMargin
    )
    assert(!result.hasErrors, result.output)

  test("app code cannot write or delete a stored file, through FileStorage or a concrete storage"):
    val result = compileApp(
      """  def store(storage: FileStorage)(using ReadEffect): Unit =
        |    val _ = storage.put_!("avatars/ana.png", Array[Byte](1), None)
        |  def forget(storage: FileStorage)(using ReadEffect): Unit =
        |    val _ = storage.delete_!("avatars/ana.png")
        |  def forgetLocal(storage: LocalFileStorage)(using ReadEffect): Unit =
        |    val _ = storage.delete_!("avatars/ana.png")""".stripMargin
    )
    assert(result.hasErrors, result.output)
    assert(
      result.output.contains("value put_! is not a member of marcel.effects.FileStorage"),
      result.output
    )
    assert(
      result.output.contains("value delete_! is not a member of marcel.effects.FileStorage"),
      result.output
    )
    assert(result.output.contains("method delete_! cannot be accessed"), result.output)

  test("the framework's backend, its write modes and StoredFile are out of app code's reach"):
    val result = compileApp(
      """  val mode = WriteMode.Replace
        |  val stored: Option[StoredFile] = None
        |  def write(storage: marcel.effects.FileStorageBackend): Unit = ()""".stripMargin
    )
    assert(result.hasErrors, result.output)
    assert(result.output.contains("Not found: WriteMode"), result.output)
    assert(result.output.contains("Not found: type StoredFile"), result.output)
    assert(result.output.contains("trait FileStorageBackend cannot be accessed"), result.output)

  test("an app's own FileStorage from the previous version fails as an unimplemented class"):
    val result = compileApp(
      """  final class AppStorage extends FileStorage:
        |    def read_!(path: String)(using
        |        ReadEffect
        |    ): Either[PortFailure[FileStorageError], Array[Byte]] = Right(Array.emptyByteArray)
        |    def url(path: String): Either[String, String] = Right(path)""".stripMargin
    )
    assert(result.hasErrors, result.output)
    assert(result.output.contains("class AppStorage needs to be abstract"), result.output)
    assert(
      result.output.contains("def url(file: marcel.entity.StoredFileRef): String"),
      result.output
    )
