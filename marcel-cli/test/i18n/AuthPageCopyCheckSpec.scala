package marcel.cli.i18n

import marcel.cli.report.*
import marcel.cli.workspace.*
import marcel.core.EnumName
import marcel.i18n.{CopyCatalog, CopyEntry, EnumCaseCopy}
import munit.FunSuite

import java.nio.charset.StandardCharsets
import java.nio.file.Files

class AuthPageCopyCheckSpec extends FunSuite:

  private val appCopy = CopyCatalog
    .of(
      List(
        CopyEntry.Text("welcomeBack", "Welcome back", None, Nil),
        CopyEntry.Plural("bookingCount", "{n} booking", "{n} bookings", None, Nil),
        CopyEntry.Enum("status", EnumName("Status"), List(EnumCaseCopy("Open", "Open")))
      )
    )
    .fold(problems => fail(problems.map(_.render).mkString("; ")), identity)

  private def write(root: WorkspaceLayout, relativePath: String, body: String): Unit =
    val path = root.resolve(relativePath)
    Files.createDirectories(path.getParent)
    Files.writeString(path, body, StandardCharsets.UTF_8): Unit

  test("known auth overrides report unknown, plural and enum app references against the manifest"):
    val root = WorkspaceLayout(Files.createTempDirectory("marcel-auth-copy-check"))
    write(
      root,
      "web/auth-login.html",
      "{{copy:app.welcomeBack}} {{copy:app.bookingCount}} {{copy:app.status}} " +
        "{{copy:app.missing}} {{copy:app.missing}}"
    )

    val issues = AuthPageCopyCheck.check(root, CopySource.App(appCopy))

    assertEquals(issues.map(_.code), List(I18nCode.I18nAuthCopyUnknown))
    assertEquals(issues.map(_.path), List("web/auth-login.html"))
    assertEquals(
      issues.map(_.message),
      List("unknown app copy reference(s): app.bookingCount, app.missing, app.status")
    )

  test("files outside the auth override inventory are not scanned"):
    val root = WorkspaceLayout(Files.createTempDirectory("marcel-auth-copy-check"))
    write(root, "web/index.html", "{{copy:app.missing}}")
    write(root, "web/auth-custom.html", "{{copy:app.missing}}")

    assertEquals(AuthPageCopyCheck.check(root, CopySource.App(appCopy)), Nil)

  test("contract-only mode does not inspect auth overrides without an artifact"):
    val root = WorkspaceLayout(Files.createTempDirectory("marcel-auth-copy-check"))
    write(root, "web/auth-login.js", "const label = '{{copy:app.missing}}';")

    assertEquals(AuthPageCopyCheck.check(root, CopySource.ContractOnly), Nil)

  test("malformed UTF-8 in an auth override is a file diagnostic"):
    val root = WorkspaceLayout(Files.createTempDirectory("marcel-auth-copy-check"))
    val path = root.resolve("web/auth-login.html")
    Files.createDirectories(path.getParent)
    Files.write(path, Array(0xc3.toByte)): Unit

    val issues = AuthPageCopyCheck.check(root, CopySource.App(appCopy))

    assertEquals(issues.map(_.code), List(I18nCode.I18nFileInvalid))
    assertEquals(issues.map(_.path), List("web/auth-login.html"))
    assert(issues.head.message.startsWith("could not read auth override as UTF-8:"))

  test("an auth override path that cannot be read as a file is a file diagnostic"):
    val root = WorkspaceLayout(Files.createTempDirectory("marcel-auth-copy-check"))
    Files.createDirectories(root.resolve("web/auth-register.html"))

    val issues = AuthPageCopyCheck.check(root, CopySource.App(appCopy))

    assertEquals(issues.map(_.code), List(I18nCode.I18nFileInvalid))
    assertEquals(issues.map(_.path), List("web/auth-register.html"))
    assert(issues.head.message.startsWith("could not read auth override as UTF-8:"))
