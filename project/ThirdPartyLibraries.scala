import java.util.zip.ZipFile

import sbt.{given, *}
import sbt.Keys.*
import sbt.internal.util.MessageOnlyException

import scala.jdk.CollectionConverters.*
import scala.util.Using

/** Writes the notices of the Maven libraries that apps and the SDK distribute. */
object ThirdPartyLibraries:
  val thirdPartyLibraries = taskKey[File](
    "Rewrites the committed notices of the libraries the framework and the CLI resolve."
  )

  /** License texts copied from projects whose jars carry none, by the modules they cover. */
  private val upstreamNotices: Map[String, Set[String]] = Map(
    "cats" -> Set(
      "org.typelevel:algebra",
      "org.typelevel:cats-core",
      "org.typelevel:cats-kernel"
    ),
    "cats-collections" -> Set("org.typelevel:cats-collections-core"),
    "cats-parse" -> Set("org.typelevel:cats-parse"),
    "cldr" -> Set("io.github.cquiroz:cldr-api"),
    "fs2" -> Set("co.fs2:fs2-core", "co.fs2:fs2-io"),
    "geny" -> Set("com.lihaoyi:geny"),
    "idna4s" -> Set("org.typelevel:idna4s-core"),
    "java-jwt" -> Set("com.auth0:java-jwt"),
    "jawn" -> Set("org.typelevel:jawn-parser"),
    "jbcrypt" -> Set("org.mindrot:jbcrypt"),
    "portable-scala-reflect" -> Set("org.portable-scala:portable-scala-reflect"),
    "scala-asm" -> Set("org.scala-lang.modules:scala-asm"),
    "scala-java-locales" -> Set("io.github.cquiroz:scala-java-locales"),
    "scala-java-time" -> Set("io.github.cquiroz:scala-java-time"),
    "scalajs-dom" -> Set("org.scala-js:scalajs-dom"),
    "scalameta" -> Set(
      "org.scalameta:common",
      "org.scalameta:common2",
      "org.scalameta:io",
      "org.scalameta:parsers",
      "org.scalameta:scalameta",
      "org.scalameta:trees",
      "org.scalameta:trees2"
    ),
    "scalatags" -> Set("com.lihaoyi:scalatags"),
    "scodec-bits" -> Set("org.scodec:scodec-bits"),
    "slf4j" -> Set("org.slf4j:slf4j-api"),
    "sourcecode" -> Set("com.lihaoyi:sourcecode"),
    "tyrian" -> Set(
      "io.indigoengine:tyrian",
      "io.indigoengine:tyrian-io",
      "io.indigoengine:tyrian-tags"
    ),
    "uuid-creator" -> Set("com.github.f4b6a3:uuid-creator"),
    "vault" -> Set("org.typelevel:vault")
  )

  // THIRD-PARTY-NOTICES.md covers what this repository vendors.
  private val coveredElsewhere = Set("dev.marcel", "io.github.felipehummel")

  private final case class Library(
      name: String,
      version: String,
      licenses: Seq[String],
      jars: Seq[File]
  ):
    def isApache: Boolean = licenses.nonEmpty && licenses.forall(_.contains("Apache"))
    // MIT-0 asks for no notice.
    def needsNotice: Boolean = !isApache && licenses != Seq("MIT-0")

  private val scalaSuffix = "(_sjs1)?_(3|2\\.13)$".r
  private val noticeEntry = "(?i)(.*/)?[^/]*(license|licence|notice|copying)[^/]*".r
  private val codeEntry = ".*\\.(class|tasty|sjsir|scala|java)$".r

  private def librariesOf(report: UpdateReport): Seq[Library] =
    report.configurations
      .filter(_.configuration.name == "runtime")
      .flatMap(_.modules)
      .filterNot(module => module.evicted || coveredElsewhere(module.module.organization))
      .map { module =>
        val id = module.module
        Library(
          s"${id.organization}:${scalaSuffix.replaceFirstIn(id.name, "")}",
          id.revision,
          module.licenses.map(_._1).distinct,
          module.artifacts.map(_._2).filter(_.getName.endsWith(".jar"))
        )
      }

  private def packagedNotices(library: Library): Seq[String] =
    library.jars.flatMap { jar =>
      Using.resource(new ZipFile(jar)) { zip =>
        zip.entries.asScala
          .filterNot(entry => entry.isDirectory || codeEntry.matches(entry.getName))
          .filter(entry => noticeEntry.matches(entry.getName))
          .map(entry => new String(zip.getInputStream(entry).readAllBytes(), "UTF-8"))
          .toList
      }
    }

  private def words(text: String): String = text.split("\\s+").filter(_.nonEmpty).mkString(" ")

  private def tidy(text: String): String =
    text.linesIterator.map(_.stripTrailing).mkString("\n").strip

  /** The notices document, or the libraries whose notice is unknown. */
  private def render(
      libraries: Seq[Library],
      apacheText: String,
      upstreamText: String => String
  ): Either[Seq[String], String] =
    val upstreamByLibrary =
      for (notice, names) <- upstreamNotices.toSeq; name <- names yield name -> notice
    val upstreamOf = upstreamByLibrary.toMap
    val texts = libraries.flatMap { library =>
      val packaged = packagedNotices(library).filter(text => words(text) != words(apacheText))
      val upstream = upstreamOf.get(library.name).map(upstreamText)
      (packaged ++ upstream).map(text => tidy(text) -> library.name)
    }
    val covered = texts.map(_._2).toSet
    val unknown =
      libraries
        .filter(library => library.needsNotice && !covered(library.name))
        .map(library => s"${library.name} ${library.version} (${library.licenses.mkString(", ")})")
    val unused = upstreamOf.keySet -- libraries.map(_.name)
    if unknown.nonEmpty || unused.nonEmpty then
      Left(unknown.distinct ++ unused.map(name => s"$name is listed but no longer used"))
    else
      val list = libraries
        .map(library => s"- ${library.name} ${library.version}: ${library.licenses.mkString(", ")}")
        .distinct
        .sorted
      val sections = texts
        .groupMap(_._1)(_._2)
        .toSeq
        .map((text, names) => names.distinct.sorted.mkString(", ") -> text)
        .sorted
      val rule = "=" * 80
      Right(
        (Seq(
          "Notices of the libraries that Marcel, its CLI and apps built with it contain",
          list.mkString("\n")
        ) ++ (("Libraries under the Apache License 2.0" -> tidy(apacheText)) +: sections).map(
          (title, text) => s"$rule\n$title\n$rule\n\n$text"
        )).mkString("", "\n\n", "\n")
      )

  val settings: Seq[Setting[?]] = Seq(
    thirdPartyLibraries := Def.uncached {
      val root = (ThisBuild / baseDirectory).value
      val libraries = Seq(
        (LocalProject("frameworkJVM") / update).value,
        (LocalProject("frameworkJS") / update).value,
        (LocalProject("marcelCli") / update).value
      ).flatMap(librariesOf)
      val target =
        root / "framework/shared/resources/META-INF/marcel-framework/THIRD-PARTY-LIBRARIES.txt"
      render(
        libraries,
        IO.read(root / "LICENSES/Apache-2.0.txt"),
        notice => IO.read(root / s"framework/third-party-licenses/$notice.txt")
      ) match
        case Left(problems) =>
          throw MessageOnlyException(
            problems.mkString(
              "Fix upstreamNotices in project/ThirdPartyLibraries.scala:\n",
              "\n",
              ""
            )
          )
        case Right(document) => IO.write(target, document)
      target
    }
  )
