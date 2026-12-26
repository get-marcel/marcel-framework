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

  // `libraries`: organization:name:version globs; `source`: newest release.
  private final case class Upstream(source: String, libraries: String*):
    def covers(library: Library): Boolean =
      libraries.exists(GlobFilter(_).accept(library.coordinates))

  // Keys name directories in framework/third-party-licenses.
  private val upstreamNotices: Seq[(String, Upstream)] = Seq(
    "case-insensitive" -> Upstream(
      "https://github.com/typelevel/case-insensitive/tree/v1.5.0",
      "org.typelevel:case-insensitive:1.5.0"
    ),
    "cats" -> Upstream(
      "https://github.com/typelevel/cats/tree/v2.13.0",
      "org.typelevel:algebra:2.13.0",
      "org.typelevel:cats-core:2.13.0",
      "org.typelevel:cats-kernel:2.13.0"
    ),
    "cats-collections" -> Upstream(
      "https://github.com/typelevel/cats-collections/tree/v0.9.10",
      "org.typelevel:cats-collections-core:0.9.10"
    ),
    "cats-effect" -> Upstream(
      "https://github.com/typelevel/cats-effect/tree/v3.7.1",
      "org.typelevel:cats-effect*:3.6.1",
      "org.typelevel:cats-effect*:3.7.1"
    ),
    "cats-mtl" -> Upstream(
      "https://github.com/typelevel/cats-mtl/tree/v1.7.0",
      "org.typelevel:cats-mtl:1.3.1",
      "org.typelevel:cats-mtl:1.7.0"
    ),
    "cats-parse" -> Upstream(
      "https://github.com/typelevel/cats-parse/tree/v1.1.0",
      "org.typelevel:cats-parse:1.1.0"
    ),
    "circe" -> Upstream(
      "https://github.com/circe/circe/tree/v0.14.17",
      "io.circe:*:0.14.17"
    ),
    "eventstream" -> Upstream(
      "https://github.com/awslabs/aws-eventstream-java/tree/7be2dd80e12f8835674c8ffb0f4a2efb64c7b585",
      "software.amazon.eventstream:eventstream:1.0.1"
    ),
    "fastparse" -> Upstream(
      "https://github.com/com-lihaoyi/fastparse/tree/3.1.1",
      "org.scalameta:trees:4.17.3"
    ),
    "fs2" -> Upstream(
      "https://github.com/typelevel/fs2/tree/v3.14.0",
      "co.fs2:*:3.12.0",
      "co.fs2:*:3.14.0"
    ),
    "geny" -> Upstream(
      "https://github.com/com-lihaoyi/geny/tree/1.1.0",
      "com.lihaoyi:geny:1.1.0",
      "org.scalameta:trees:4.17.3"
    ),
    "http4s" -> Upstream(
      "https://github.com/http4s/http4s/tree/v0.23.38",
      "org.http4s:*:0.23.38"
    ),
    "idna4s" -> Upstream(
      "https://github.com/typelevel/idna4s/tree/v0.1.0",
      "org.typelevel:idna4s-core:0.1.0"
    ),
    "java-jwt" -> Upstream(
      "https://github.com/auth0/java-jwt/tree/4.5.2",
      "com.auth0:java-jwt:4.5.2"
    ),
    "jawn" -> Upstream(
      "https://github.com/typelevel/jawn/tree/v1.8.0",
      "org.typelevel:jawn-parser:1.8.0"
    ),
    "jbcrypt" -> Upstream(
      "https://github.com/djmdjm/jBCrypt/tree/0c28b698e79b132391be8333107040d774c79995",
      "org.mindrot:jbcrypt:0.4"
    ),
    "json-schema-validator" -> Upstream(
      "https://github.com/networknt/json-schema-validator/tree/2.0.4",
      "com.networknt:json-schema-validator:2.0.4"
    ),
    "netty" -> Upstream(
      "https://github.com/netty/netty/tree/netty-4.1.133.Final",
      "io.netty:netty-buffer:4.1.133.Final",
      "io.netty:netty-codec:4.1.133.Final",
      "io.netty:netty-codec-http:4.1.133.Final",
      "io.netty:netty-codec-http2:4.1.133.Final",
      "io.netty:netty-common:4.1.133.Final",
      "io.netty:netty-handler:4.1.133.Final",
      "io.netty:netty-resolver:4.1.133.Final",
      "io.netty:netty-transport:4.1.133.Final",
      "io.netty:netty-transport-classes-epoll:4.1.133.Final",
      "io.netty:netty-transport-native-unix-common:4.1.133.Final"
    ),
    "portable-scala-reflect" -> Upstream(
      "https://github.com/portable-scala/portable-scala-reflect/tree/v1.1.3",
      "org.portable-scala:portable-scala-reflect:1.1.3"
    ),
    "reactive-streams" -> Upstream(
      "https://github.com/reactive-streams/reactive-streams-jvm/tree/v1.0.4",
      "org.reactivestreams:reactive-streams:1.0.4"
    ),
    "sbt" -> Upstream(
      "https://github.com/sbt/sbt/tree/v1.11.5",
      "org.scala-sbt:util-interface:1.11.5"
    ),
    "sbt-locales" -> Upstream(
      "https://github.com/cquiroz/sbt-locales/tree/v4.5.0",
      "io.github.cquiroz:cldr-api:4.5.0"
    ),
    "scala-asm" -> Upstream(
      "https://github.com/scala/scala-asm/tree/v9.9.0-scala-1",
      "org.scala-lang.modules:scala-asm:9.9.0-scala-1"
    ),
    "scala-java-locales" -> Upstream(
      "https://github.com/cquiroz/scala-java-locales/tree/v1.5.4",
      "io.github.cquiroz:scala-java-locales:1.5.4"
    ),
    "scala-java-time" -> Upstream(
      "https://github.com/cquiroz/scala-java-time/tree/v2.6.0",
      "io.github.cquiroz:scala-java-time:2.6.0"
    ),
    "scala-js" -> Upstream(
      "https://github.com/scala-js/scala-js/tree/v1.22.0",
      "org.scala-js:*:1.22.0"
    ),
    "scala-js-dom" -> Upstream(
      "https://github.com/scala-js/scala-js-dom/tree/v2.8.0",
      "org.scala-js:scalajs-dom:2.8.0"
    ),
    "scala3" -> Upstream(
      "https://github.com/scala/scala3/tree/3.9.0",
      "org.scala-lang:*:3.9.0",
      "org.scala-js:scalajs-scalalib:3.9.0"
    ),
    "scalameta" -> Upstream(
      "https://github.com/scalameta/scalameta/tree/v4.17.3",
      "org.scalameta:*:4.17.3"
    ),
    "scalatags" -> Upstream(
      "https://github.com/com-lihaoyi/scalatags/tree/0.13.1",
      "com.lihaoyi:scalatags:0.13.1"
    ),
    "scodec-bits" -> Upstream(
      "https://github.com/scodec/scodec-bits/tree/v1.2.5",
      "org.scodec:scodec-bits:1.1.38",
      "org.scodec:scodec-bits:1.2.5"
    ),
    "slf4j" -> Upstream(
      "https://github.com/qos-ch/slf4j/tree/v_1.7.36",
      "org.slf4j:slf4j-api:1.7.36"
    ),
    "sourcecode" -> Upstream(
      "https://github.com/com-lihaoyi/sourcecode/tree/0.4.4",
      "com.lihaoyi:sourcecode:0.4.0",
      "com.lihaoyi:sourcecode:0.4.4"
    ),
    "sqlite-jdbc" -> Upstream(
      "https://github.com/xerial/sqlite-jdbc/tree/3.53.2.0",
      "org.xerial:sqlite-jdbc:3.53.2.0"
    ),
    "tyrian" -> Upstream(
      "https://github.com/PurpleKingdomGames/tyrian/tree/v0.14.0",
      "io.indigoengine:*:0.14.0"
    ),
    "uuid-creator" -> Upstream(
      "https://github.com/f4b6a3/uuid-creator/tree/uuid-creator-6.1.1",
      "com.github.f4b6a3:uuid-creator:6.1.1"
    ),
    "vault" -> Upstream(
      "https://github.com/typelevel/vault/tree/v3.7.0",
      "org.typelevel:vault:3.7.0"
    ),
    "zinc" -> Upstream(
      "https://github.com/sbt/zinc/tree/v1.12.0",
      "org.scala-sbt:compiler-interface:1.12.0"
    )
  )

  // Apache projects that publish no NOTICE file.
  private val withoutNotice: Seq[Upstream] = Seq(
    Upstream(
      "https://github.com/Iltotore/iron/tree/v3.3.1",
      "io.github.iltotore:iron:3.3.1"
    ),
    Upstream(
      "https://github.com/Log4s/log4s/tree/v1.10.0",
      "org.log4s:log4s:1.10.0"
    ),
    Upstream(
      "https://github.com/ethlo/itu/tree/v1.14.0",
      "com.ethlo.time:itu:1.14.0"
    ),
    Upstream(
      "https://github.com/http4s/http4s-crypto/tree/v0.2.5",
      "org.http4s:http4s-crypto:0.2.5"
    ),
    Upstream(
      "https://github.com/scala-js/scala-js-macrotask-executor/tree/v1.1.1",
      "org.scala-js:scala-js-macrotask-executor:1.1.1"
    ),
    Upstream(
      "https://github.com/softwaremill/magnolia/tree/scala3-v1.3.24",
      "com.softwaremill.magnolia1_3:magnolia:1.3.24"
    ),
    Upstream(
      "https://github.com/softwaremill/sttp/tree/v4.1.0",
      "com.softwaremill.sttp.client4:*:4.1.0"
    ),
    Upstream(
      "https://github.com/softwaremill/sttp-ai/tree/v0.12.0",
      "com.softwaremill.sttp.ai:*:0.12.0"
    ),
    Upstream(
      "https://github.com/softwaremill/sttp-apispec/tree/v0.12.0",
      "com.softwaremill.sttp.apispec:*:0.12.0"
    ),
    Upstream(
      "https://github.com/softwaremill/sttp-model/tree/v1.9.0",
      "com.softwaremill.sttp.model:*:1.9.0"
    ),
    Upstream(
      "https://github.com/softwaremill/sttp-shared/tree/v1.6.0",
      "com.softwaremill.sttp.shared:*:1.6.0"
    ),
    Upstream(
      "https://github.com/softwaremill/tapir/tree/v1.14.0",
      "com.softwaremill.sttp.tapir:*:1.14.0"
    ),
    Upstream(
      "https://github.com/twitter/hpack/tree/hpack-parent-1.0.2",
      "com.twitter:hpack:1.0.2"
    ),
    Upstream(
      "https://github.com/typelevel/jawn-fs2/tree/v2.6.0",
      "org.typelevel:jawn-fs2:2.6.0"
    ),
    Upstream(
      "https://github.com/typelevel/literally/tree/v1.2.0",
      "org.typelevel:literally:1.2.0"
    ),
    Upstream(
      "https://github.com/typelevel/log4cats/tree/v2.8.0",
      "org.typelevel:log4cats-*:2.8.0"
    ),
    Upstream(
      "https://bitbucket.org/snakeyaml/snakeyaml/src/snakeyaml-2.3",
      "org.yaml:snakeyaml:2.3"
    )
  )

  // THIRD-PARTY-NOTICES.md covers what this repository vendors.
  private val coveredElsewhere = Set("dev.marcel", "io.github.felipehummel")

  private final case class Library(
      name: String,
      version: String,
      licenses: Seq[String],
      jars: Seq[File]
  ):
    def coordinates: String = s"$name:$version"
    def isApache: Boolean = licenses.nonEmpty && licenses.forall(apacheNames)

  private enum Problem:
    case NoticeUnknown(library: Library)
    case CoversNothing(libraries: String, source: String)

    def instruction: String = this match
      case NoticeUnknown(library) =>
        s"""${library.coordinates} (${library.licenses.mkString(", ")}): notice unknown.
           |  Read the license and notice files its project publishes for this release.
           |  Copy them to framework/third-party-licenses and add them to upstreamNotices.
           |  An Apache project without a NOTICE goes in withoutNotice instead.""".stripMargin
      case CoversNothing(libraries, source) =>
        s"""$libraries: no library matches.
           |  After an upgrade, compare $source with the new release and update the entry.
           |  Otherwise remove it, and its texts when nothing else uses them.""".stripMargin

  private val apacheNames = Set(
    "Apache-2.0",
    "Apache 2.0",
    "Apache License Version 2.0",
    "Apache License, Version 2.0",
    "The Apache Software License, Version 2.0"
  )
  private val scalaSuffix = "(_sjs1)?_(3|2\\.13)$".r
  private val licenseEntry = "(?i)(.*/)?[^/]*(license|licence|copying)[^/]*".r
  private val noticeEntry = "(?i)(.*/)?[^/]*notice[^/]*".r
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

  private def packagedTexts(library: Library): Seq[(String, String)] =
    library.jars.flatMap { jar =>
      Using.resource(new ZipFile(jar)) { zip =>
        zip.entries.asScala
          .filterNot(entry => entry.isDirectory || codeEntry.matches(entry.getName))
          .filter(entry =>
            licenseEntry.matches(entry.getName) || noticeEntry.matches(entry.getName)
          )
          .map(entry =>
            entry.getName -> new String(zip.getInputStream(entry).readAllBytes(), "UTF-8")
          )
          .toList
      }
    }

  private def upstreamText(directory: File): String =
    val files = (directory ** "*")
      .get()
      .filter(_.isFile)
      .map(file => IO.relativize(directory, file).get -> tidy(IO.read(file)))
    files.sorted match
      case Seq() => throw MessageOnlyException(s"$directory has no license text")
      case Seq((_, text)) => text
      case several =>
        several.map((name, text) => s"--- $name ---\n\n$text").mkString("\n\n")

  private def words(text: String): String = text.split("\\s+").filter(_.nonEmpty).mkString(" ")

  private def tidy(text: String): String =
    text.linesIterator.map(_.stripTrailing).mkString("\n").strip

  private def isNoticeKnown(library: Library): Boolean =
    val requiredEntry = if library.isApache then noticeEntry else licenseEntry
    upstreamNotices.exists((_, upstream) => upstream.covers(library)) ||
    (library.isApache && withoutNotice.exists(_.covers(library))) ||
    packagedTexts(library).exists((name, _) => requiredEntry.matches(name))

  private def problemsOf(libraries: Seq[Library]): Seq[Problem] =
    val unknown = libraries.filterNot(isNoticeKnown).distinctBy(_.coordinates)
    val unused =
      for
        upstream <- upstreamNotices.map(_._2) ++ withoutNotice
        glob <- upstream.libraries
        if !libraries.exists(library => GlobFilter(glob).accept(library.coordinates))
      yield Problem.CoversNothing(glob, upstream.source)
    unknown.map(Problem.NoticeUnknown(_)) ++ unused

  private def render(libraries: Seq[Library], apacheText: String, upstreamTexts: File): String =
    val texts = libraries.flatMap { library =>
      val packaged =
        packagedTexts(library).map(_._2).filter(text => words(text) != words(apacheText)).map(tidy)
      val upstream = upstreamNotices.collect {
        case (directory, upstream) if upstream.covers(library) =>
          upstreamText(upstreamTexts / directory)
      }
      (packaged ++ upstream).map(_ -> library.name)
    }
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
    (Seq(
      "Notices of the libraries that Marcel, its CLI and apps built with it contain",
      "A notice can name code or license files that these libraries do not contain.",
      list.mkString("\n")
    ) ++ (("Libraries under the Apache License 2.0" -> tidy(apacheText)) +: sections).map(
      (title, text) => s"$rule\n$title\n$rule\n\n$text"
    )).mkString("", "\n\n", "\n")

  val settings: Seq[Setting[?]] = Seq(
    thirdPartyLibraries := Def.uncached {
      val root = (ThisBuild / baseDirectory).value
      val libraries = Seq(
        (LocalProject("frameworkJVM") / update).value,
        (LocalProject("frameworkJS") / update).value,
        (LocalProject("marcelCli") / update).value
      ).flatMap(librariesOf)
      val problems = problemsOf(libraries)
      if problems.nonEmpty then
        throw MessageOnlyException(
          problems
            .map(_.instruction)
            .mkString("project/ThirdPartyLibraries.scala needs changes:\n", "\n", "")
        )
      val target =
        root / "framework/shared/resources/META-INF/marcel-framework/THIRD-PARTY-LIBRARIES.txt"
      IO.write(
        target,
        render(
          libraries,
          IO.read(root / "LICENSES/Apache-2.0.txt"),
          root / "framework/third-party-licenses"
        )
      )
      target
    }
  )
