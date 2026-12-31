package marcel.cli.dev

import cats.data.NonEmptyList
import marcel.cli.i18n.I18nFailure
import marcel.cli.report.I18nCode
import marcel.cli.workspace.WorkspaceLayout
import marcel.i18n.*
import munit.FunSuite

import java.nio.file.{Files, Path}
import java.util.concurrent.atomic.AtomicInteger

class DevTranslationsSpec extends FunSuite:

  private val copy = AppCopy(
    NonEmptyList.one(Locale.PtBr),
    CopyCatalog
      .of(List(CopyEntry.Text("signIn", "Sign in", None, Nil)))
      .fold(problems => fail(problems.map(_.render).mkString), identity)
  )
  private val catalogPath = WorkspaceLayout.appCatalogFile(Locale.PtBr)

  private def server(version: Long): BuiltPart[List[Path]] =
    BuiltPart(Fingerprint.of(List(SourceFile("jvm/A.scala", version, 1))), Nil)

  private final class Fixture(answers: Iterator[Either[I18nFailure, AppCopy]]):
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-dev-translations"))
    val directory = DevDirectory(workspace)
    val reads = AtomicInteger()
    val translations = DevTranslations(
      workspace,
      directory,
      _ =>
        reads.incrementAndGet(): Unit
        answers.next()
    )

  test("a finding goes away once its translation is saved, without reading the app again") {
    val dev = Fixture(Iterator.continually(Right(copy)))
    dev.translations.problems(server(1)) match
      case TranslationProblems.Findings(List(finding)) =>
        assertEquals((finding.code, finding.path), (I18nCode.I18nMissing, catalogPath))
      case other => fail(s"expected one finding, got $other")
    assertEquals(
      dev.directory.readAppCopy().map(_.definitions.entries),
      Right(copy.definitions.entries)
    )
    dev.workspace.write(catalogPath, """{"locale":"pt-BR","messages":{"Sign in":"Entrar"}}""")
    assertEquals(dev.translations.problems(server(1)), TranslationProblems.Findings(Nil))
    assertEquals(dev.reads.get, 1)
    dev.translations.problems(server(2)): Unit
    assertEquals(dev.reads.get, 2)
  }

  test("an entry that nothing uses is not a finding") {
    val dev = Fixture(Iterator.continually(Right(copy)))
    dev.workspace.write(
      catalogPath,
      """{"locale":"pt-BR","messages":{"Sign in":"Entrar","Gone":"Sumiu"}}"""
    )
    assertEquals(dev.translations.problems(server(1)), TranslationProblems.Findings(Nil))
  }

  test("texts that cannot be read are the problem, and the earlier ones are not kept") {
    val failure = I18nFailure.AppArtifactUnreadable("the compiled app", "boom")
    val dev = Fixture(Iterator(Right(copy), Left(failure), Right(copy)))
    dev.translations.problems(server(1)): Unit
    assertEquals(
      dev.translations.problems(server(2)),
      TranslationProblems.TextsUnreadable(failure.render)
    )
    assert(dev.directory.readAppCopy().isLeft)
    dev.translations.problems(server(2)): Unit
    assertEquals(dev.reads.get, 3, "a failed read is tried again")
  }
