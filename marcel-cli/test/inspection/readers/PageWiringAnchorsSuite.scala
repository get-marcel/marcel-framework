package marcel.cli.inspection.readers

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}
import marcel.cli.inspection.tasty.*
import munit.FunSuite

import scala.jdk.CollectionConverters.*
import scala.util.Using

/** Check Scala.js anchors unavailable in the CLI's JVM-linked jar. */
class PageWiringAnchorsSuite extends FunSuite:

  private lazy val frameworkJs: Path =
    Iterator
      .iterate(Paths.get("").toAbsolutePath)(_.getParent)
      .takeWhile(_ != null)
      .map(_.resolve("framework/js"))
      .find(Files.isDirectory(_))
      .getOrElse(fail("framework/js not found from the working directory upward"))

  private def sourceOf(fileName: String): String =
    val path = frameworkJs.resolve(fileName)
    if !Files.isRegularFile(path) then
      fail(
        s"$path missing — a page-wiring anchor names this file, and the file name IS the " +
          "extension's pickled owner. Moving/renaming it must update FrameworkTypes."
      )
    Files.readString(path, StandardCharsets.UTF_8)

  private def simpleName(fqn: String): String =
    assert(fqn.startsWith("marcel."), s"anchor $fqn moved out of package marcel")
    fqn.split('.').last

  private def packageName(fqn: String): String = fqn.stripSuffix(s".${simpleName(fqn)}")

  private def declaredPackage(source: String): String =
    source.linesIterator
      .collectFirst {
        case line if line.startsWith("package ") => line.stripPrefix("package ").trim
      }
      .getOrElse(fail("framework source without a package clause"))

  private enum HandleDeclarationShape:
    case PublicCaseClass
    case PrivateConstructorClass

    def declarationStart(typeName: String, typeParameters: String): String = this match
      case PublicCaseClass => s"final case class $typeName$typeParameters("
      case PrivateConstructorClass => s"final class $typeName$typeParameters private ("

  /** Pin the type-argument order and receiver shape consumed by extraction. */
  private final case class Anchor(
      typeFqn: String,
      fileName: String,
      builderForms: Set[String],
      builderMember: String,
      typeParameters: String,
      declarationShape: HandleDeclarationShape,
      extensionHeader: String
  )

  private val anchors: List[Anchor] = List(
    Anchor(
      FrameworkMarker.ActionHandle.fullName,
      "page/ActionHandle.scala",
      FrameworkTypes.ActionBuilderForms,
      "action",
      "[S, AuthContext, A]",
      HandleDeclarationShape.PublicCaseClass,
      "extension [S, AuthContext, A, P](spec: CommandSpec[S, AuthContext, A, P])"
    ),
    Anchor(
      FrameworkMarker.CommandFormHandle.fullName,
      "page/CommandFormHandle.scala",
      FrameworkTypes.FormBuilderForms,
      "form",
      "[S, AuthContext, A]",
      HandleDeclarationShape.PublicCaseClass,
      "extension [S, AuthContext, A, P](spec: CommandSpec[S, AuthContext, A, P])"
    ),
    Anchor(
      FrameworkMarker.QueryHandle.fullName,
      "page/QueryHandle.scala",
      FrameworkTypes.QueryBuilderForms,
      "query",
      "[S, AuthContext, A, R]",
      HandleDeclarationShape.PrivateConstructorClass,
      "extension [S, AuthContext, A, P, R](spec: QuerySpec[S, AuthContext, A, P, R])"
    )
  )

  test("every Scala.js-only marker is a class framework/js declares in its package") {
    val allSources = Using.resource(Files.walk(frameworkJs))(
      _.iterator.asScala
        .filter(path => Files.isRegularFile(path) && path.toString.endsWith(".scala"))
        .map(Files.readString(_, StandardCharsets.UTF_8))
        .toList
    )
    FrameworkMarker.values.filter(_.isScalaJsOnly).foreach { marker =>
      val sources = allSources.filter(declaredPackage(_) == packageName(marker.fullName))
      val declaration = s"(?m)^(?:[a-z]+ )*class ${simpleName(marker.fullName)}\\b".r
      assert(
        sources.exists(declaration.findFirstIn(_).isDefined),
        s"${marker.fullName} is no class in framework/js; renamed or moved? Update FrameworkMarker"
      )
    }
  }

  test("every js-only handle anchor matches a real framework declaration") {
    anchors.foreach { anchor =>
      val source = sourceOf(anchor.fileName)
      assertEquals(declaredPackage(source), packageName(anchor.typeFqn), anchor.fileName)
      val typeName = simpleName(anchor.typeFqn)
      val expectedDeclarationStart =
        anchor.declarationShape.declarationStart(typeName, anchor.typeParameters)
      assert(
        source.contains(expectedDeclarationStart),
        s"${anchor.fileName} no longer declares `${expectedDeclarationStart}...` " +
          "— this guard pins both extractor type-argument indexing and the lifecycle-construction boundary"
      )
      assertSpecExtension(
        anchor.fileName,
        anchor.extensionHeader,
        anchor.builderMember,
        anchor.builderForms
      )
    }
  }

  test("the live-query watch anchor matches the framework's extension") {
    assertSpecExtension(
      "page/Live.scala",
      "extension [A, R](spec: LiveQuerySpec[?, ?, A, ?, R])",
      "watch",
      FrameworkTypes.LiveQueryWatchForms
    )
  }

  private def assertSpecExtension(
      fileName: String,
      extensionHeader: String,
      member: String,
      forms: Set[String]
  ): Unit =
    val source = sourceOf(fileName)
    assert(
      source.contains(extensionHeader),
      s"$fileName no longer declares `$extensionHeader` — the extractor reads " +
        "the spec receiver off this extension's first term argument"
    )
    assert(
      s"(?m)^\\s*def $member\\b".r.findFirstIn(source).isDefined,
      s"$fileName no longer declares the `$member` extension — update FrameworkTypes"
    )
    val fileStem = Paths.get(fileName).getFileName.toString.stripSuffix(".scala")
    val expectedOwner = s"${declaredPackage(source)}.$fileStem$$package$$"
    assert(
      forms.contains(s"$expectedOwner.$member"),
      s"forms for $member do not anchor on $expectedOwner"
    )
