package marcel.test

import marcel.entity.StoredFileRef
import marcel.effects.{LocalFileStorage, S3FileStorage, S3FileStorageConfig}
import munit.FunSuite

import java.nio.file.{Files, Path}

class StoredFileKeySpec extends FunSuite:

  private lazy val storageRoot: Path = Files.createTempDirectory("stored-file-key-spec-")
  private lazy val storage: LocalFileStorage = LocalFileStorage(storageRoot, "/__marcel/files")
  private lazy val userContentRoot: Path = storageRoot.resolve("user-content")

  private val nul: String = 0.toChar.toString

  test("a reference refuses every key that is not a normalized relative path"):
    val refused = List(
      "",
      "/etc/passwd",
      """\windows\system32""",
      """uploads\..\..\etc\passwd""",
      "..",
      "../secrets.env",
      "uploads/../../secrets.env",
      ".",
      "uploads/./avatar.png",
      "uploads//avatar.png",
      "uploads/avatar.png/",
      s"uploads/av${nul}atar.png"
    )
    refused.foreach(key => assert(StoredFileRef.fromKey(key).isLeft, s"accepted '$key'"))

  test("every key a reference holds resolves verbatim under the user-content root"):
    val keys = List(
      "avatar.png",
      "uploads/2026/avatar.png",
      " receipt.pdf",
      "uploads/report.pdf ",
      "...",
      "uploads/%2e%2e/%2e%2e/passwd",
      "uploads/relatório café.png",
      "uploads/.htaccess"
    )
    keys.foreach { key =>
      val destination = storage.destination(fileAt(key))
      assertEquals(userContentRoot.relativize(destination).toString, key)
      assert(destination.normalize().startsWith(userContentRoot), s"'$key' left the root")
    }

  test("url percent-encodes each segment and keeps the separators literal"):
    assertEquals(
      storage.url(fileAt("uploads/my report.png")),
      "/__marcel/files/content/uploads/my%20report.png"
    )

  test("url encodes non-ASCII as UTF-8 percent escapes"):
    assertEquals(
      storage.url(fileAt("uploads/café.png")),
      "/__marcel/files/content/uploads/caf%C3%A9.png"
    )

  test("url double-encodes an already percent-encoded segment so it cannot decode into traversal"):
    // Raw %2e%2e would let a proxy decode the link into "..".
    assertEquals(
      storage.url(fileAt("uploads/%2e%2e/x.png")),
      "/__marcel/files/content/uploads/%252e%252e/x.png"
    )

  test("url encodes a segment containing a plus sign as %2B, never as a space"):
    assertEquals(
      storage.url(fileAt("uploads/a+b.png")),
      "/__marcel/files/content/uploads/a%2Bb.png"
    )

  test("url strips exactly one trailing slash from the configured public prefix"):
    val trailingSlashStorage = LocalFileStorage(storageRoot, "/apps/app-1/__marcel/files/")
    assertEquals(
      trailingSlashStorage.url(fileAt("x.png")),
      "/apps/app-1/__marcel/files/content/x.png"
    )

  test("the S3 CDN url percent-encodes the key prefix segments too"):
    val config = S3FileStorageConfig(
      bucket = "fleet",
      keyPrefix = "apps/app 1",
      publicBaseUrl = Some("https://cdn.example.com/")
    )
    assertEquals(
      S3FileStorage.url(config, fileAt("uploads/café.png")),
      "https://cdn.example.com/apps/app%201/uploads/caf%C3%A9.png"
    )

  private def objectUrl(keyPrefix: String, key: String): String =
    val config = S3FileStorageConfig(
      bucket = "fleet",
      keyPrefix = keyPrefix,
      publicBaseUrl = Some("https://cdn.example.com")
    )
    S3FileStorage.url(config, fileAt(key)).stripPrefix("https://cdn.example.com/")

  test("the S3 object key is the reference's key when no key prefix is configured"):
    assertEquals(objectUrl("", "uploads/avatar.png"), "uploads/avatar.png")

  test("the S3 object key treats a blank key prefix as no prefix"):
    assertEquals(objectUrl("   ", "uploads/avatar.png"), "uploads/avatar.png")

  test("the S3 object key strips whitespace and one leading and trailing slash from the prefix"):
    assertEquals(objectUrl("  /apps/app-1/  ", "x.png"), "apps/app-1/x.png")

  test("the S3 object key joins prefix and key with exactly one separator"):
    assertEquals(objectUrl("apps/app-1", "x.png"), "apps/app-1/x.png")
