import java.nio.ByteBuffer
import java.nio.charset.CharacterCodingException
import java.nio.charset.StandardCharsets.{ISO_8859_1, UTF_8}
import java.util.zip.ZipFile

import sbt.{given, *}
import sbt.Keys.*
import sbt.internal.util.MessageOnlyException

import scala.jdk.CollectionConverters.*
import scala.util.Using
import scala.util.matching.Regex

/** Writes the notices of the Maven libraries that apps and the SDK distribute. */
object ThirdPartyLibraries:
  val thirdPartyLibraries = taskKey[File](
    "Rewrites the committed notices of the libraries the framework and the CLI resolve."
  )

  private enum UpstreamRecord(
      val newestReleaseUrl: String,
      val coordinateGlobs: Seq[String],
      val packedCodeLicenses: Seq[String] = Nil
  ):
    case CopiedTexts(textDirectory: String, releaseUrl: String, globs: String*)
        extends UpstreamRecord(releaseUrl, globs)
    // The pom of a library that packs others names only its own license.
    case CopiedTextsWithPackedCode(
        textDirectory: String,
        packedLicenses: Seq[String],
        releaseUrl: String,
        globs: String*
    ) extends UpstreamRecord(releaseUrl, globs, packedLicenses)
    case ApacheWithoutNotice(releaseUrl: String, globs: String*)
        extends UpstreamRecord(releaseUrl, globs)
  import UpstreamRecord.*

  private val upstreamRecords: Seq[UpstreamRecord] = Seq(
    CopiedTexts(
      "brotli4j",
      "https://github.com/hyperxpro/Brotli4j/tree/v1.24.0",
      "com.aayushatharva.brotli4j:*:1.24.0"
    ),
    CopiedTexts(
      "case-insensitive",
      "https://github.com/typelevel/case-insensitive/tree/v1.5.0",
      "org.typelevel:case-insensitive:1.5.0"
    ),
    CopiedTexts(
      "cats",
      "https://github.com/typelevel/cats/tree/v2.13.0",
      "org.typelevel:algebra:2.13.0",
      "org.typelevel:cats-core:2.13.0",
      "org.typelevel:cats-kernel:2.13.0"
    ),
    CopiedTexts(
      "cats-collections",
      "https://github.com/typelevel/cats-collections/tree/v0.9.10",
      "org.typelevel:cats-collections-core:0.9.10"
    ),
    CopiedTexts(
      "cats-effect",
      "https://github.com/typelevel/cats-effect/tree/v3.7.1",
      "org.typelevel:cats-effect*:3.6.1",
      "org.typelevel:cats-effect*:3.7.1"
    ),
    CopiedTexts(
      "cats-mtl",
      "https://github.com/typelevel/cats-mtl/tree/v1.7.0",
      "org.typelevel:cats-mtl:1.3.1",
      "org.typelevel:cats-mtl:1.7.0"
    ),
    CopiedTexts(
      "cats-parse",
      "https://github.com/typelevel/cats-parse/tree/v1.1.0",
      "org.typelevel:cats-parse:1.1.0"
    ),
    CopiedTexts(
      "circe",
      "https://github.com/circe/circe/tree/v0.14.17",
      "io.circe:*:0.14.17"
    ),
    CopiedTextsWithPackedCode(
      "closure-compiler",
      Seq("MPL 1.1", "CDDL 1.0", "BSD-3-Clause", "MIT", "CC BY 2.5"),
      "https://github.com/google/closure-compiler/tree/v20220202",
      "com.google.javascript:closure-compiler:v20220202"
    ),
    CopiedTexts(
      "commons-codec",
      "https://github.com/apache/commons-codec/tree/rel/commons-codec-1.17.1",
      "commons-codec:commons-codec:1.17.1"
    ),
    CopiedTexts(
      "eventstream",
      "https://github.com/awslabs/aws-eventstream-java/tree/7be2dd80e12f8835674c8ffb0f4a2efb64c7b585",
      "software.amazon.eventstream:eventstream:1.0.1"
    ),
    CopiedTexts(
      "fastparse",
      "https://github.com/com-lihaoyi/fastparse/tree/3.1.1",
      "org.scalameta:trees:4.17.3"
    ),
    CopiedTexts(
      "fs2",
      "https://github.com/typelevel/fs2/tree/v3.14.0",
      "co.fs2:*:3.12.0",
      "co.fs2:*:3.14.0"
    ),
    CopiedTexts(
      "geny",
      "https://github.com/com-lihaoyi/geny/tree/1.1.0",
      "com.lihaoyi:geny:1.1.0",
      "org.scalameta:trees:4.17.3"
    ),
    // kyo-schema ports number parsing from Go, whose LICENSE file this is.
    CopiedTexts(
      "go",
      "https://github.com/getkyo/kyo/tree/v1.0.0-RC7",
      "io.getkyo:kyo-schema:1.0.0-RC7"
    ),
    CopiedTexts(
      "http4s",
      "https://github.com/http4s/http4s/tree/v0.23.38",
      "org.http4s:*:0.23.38"
    ),
    CopiedTexts(
      "http4s-crypto",
      "https://github.com/http4s/http4s-crypto/tree/v0.2.5",
      "org.http4s:http4s-crypto:0.2.5"
    ),
    CopiedTexts(
      "idna4s",
      "https://github.com/typelevel/idna4s/tree/v0.1.0",
      "org.typelevel:idna4s-core:0.1.0"
    ),
    CopiedTexts(
      "java-jwt",
      "https://github.com/auth0/java-jwt/tree/4.5.2",
      "com.auth0:java-jwt:4.5.2"
    ),
    CopiedTexts(
      "jawn",
      "https://github.com/typelevel/jawn/tree/v1.8.0",
      "org.typelevel:jawn-parser:1.8.0"
    ),
    CopiedTexts(
      "jbcrypt",
      "https://github.com/djmdjm/jBCrypt/tree/0c28b698e79b132391be8333107040d774c79995",
      "org.mindrot:jbcrypt:0.4"
    ),
    CopiedTexts(
      "json-schema-validator",
      "https://github.com/networknt/json-schema-validator/tree/2.0.4",
      "com.networknt:json-schema-validator:2.0.4"
    ),
    CopiedTexts(
      "netty",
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
    CopiedTexts(
      "portable-scala-reflect",
      "https://github.com/portable-scala/portable-scala-reflect/tree/v1.1.3",
      "org.portable-scala:portable-scala-reflect:1.1.3"
    ),
    CopiedTexts(
      "reactive-streams",
      "https://github.com/reactive-streams/reactive-streams-jvm/tree/v1.0.4",
      "org.reactivestreams:reactive-streams:1.0.4"
    ),
    CopiedTexts(
      "sbt",
      "https://github.com/sbt/sbt/tree/v1.11.5",
      "org.scala-sbt:util-interface:1.11.5"
    ),
    CopiedTexts(
      "sbt-locales",
      "https://github.com/cquiroz/sbt-locales/tree/v4.5.0",
      "io.github.cquiroz:cldr-api:4.5.0"
    ),
    CopiedTexts(
      "scala-asm",
      "https://github.com/scala/scala-asm/tree/v9.9.0-scala-1",
      "org.scala-lang.modules:scala-asm:9.9.0-scala-1"
    ),
    CopiedTexts(
      "scala-java-locales",
      "https://github.com/cquiroz/scala-java-locales/tree/v1.5.4",
      "io.github.cquiroz:scala-java-locales:1.5.4"
    ),
    CopiedTexts(
      "scala-java-time",
      "https://github.com/cquiroz/scala-java-time/tree/v2.6.0",
      "io.github.cquiroz:scala-java-time:2.6.0"
    ),
    CopiedTexts(
      "scala-js",
      "https://github.com/scala-js/scala-js/tree/v1.22.0",
      "org.scala-js:*:1.22.0"
    ),
    CopiedTexts(
      "scala-js-dom",
      "https://github.com/scala-js/scala-js-dom/tree/v2.8.0",
      "org.scala-js:scalajs-dom:2.8.0"
    ),
    CopiedTexts(
      "scala-parallel-collections",
      "https://github.com/scala/scala-parallel-collections/tree/v1.2.0",
      "org.scala-lang.modules:scala-parallel-collections:1.2.0"
    ),
    CopiedTexts(
      "scala3",
      "https://github.com/scala/scala3/tree/3.9.0",
      "org.scala-lang:*:3.9.0",
      "org.scala-js:scalajs-scalalib:3.9.0"
    ),
    CopiedTexts(
      "scalameta",
      "https://github.com/scalameta/scalameta/tree/v4.17.3",
      "org.scalameta:*:4.17.3"
    ),
    CopiedTexts(
      "scalatags",
      "https://github.com/com-lihaoyi/scalatags/tree/0.13.1",
      "com.lihaoyi:scalatags:0.13.1"
    ),
    CopiedTexts(
      "scodec-bits",
      "https://github.com/scodec/scodec-bits/tree/v1.2.5",
      "org.scodec:scodec-bits:1.1.38",
      "org.scodec:scodec-bits:1.2.5"
    ),
    CopiedTexts(
      "slf4j",
      "https://github.com/qos-ch/slf4j/tree/v_1.7.36",
      "org.slf4j:slf4j-api:1.7.36"
    ),
    CopiedTexts(
      "sourcecode",
      "https://github.com/com-lihaoyi/sourcecode/tree/0.4.4",
      "com.lihaoyi:sourcecode:0.4.0",
      "com.lihaoyi:sourcecode:0.4.4"
    ),
    CopiedTexts(
      "sqlite-jdbc",
      "https://github.com/xerial/sqlite-jdbc/tree/3.53.2.0",
      "org.xerial:sqlite-jdbc:3.53.2.0"
    ),
    CopiedTexts(
      "tyrian",
      "https://github.com/PurpleKingdomGames/tyrian/tree/v0.14.0",
      "io.indigoengine:*:0.14.0"
    ),
    CopiedTexts(
      "uuid-creator",
      "https://github.com/f4b6a3/uuid-creator/tree/uuid-creator-6.1.1",
      "com.github.f4b6a3:uuid-creator:6.1.1"
    ),
    CopiedTexts(
      "vault",
      "https://github.com/typelevel/vault/tree/v3.7.0",
      "org.typelevel:vault:3.7.0"
    ),
    // kyo-config ports xxHash; the text is Debian's record of its license.
    CopiedTexts(
      "xxhash",
      "https://github.com/getkyo/kyo/tree/v1.0.0-RC7",
      "io.getkyo:kyo-config:1.0.0-RC7"
    ),
    CopiedTexts(
      "zinc",
      "https://github.com/sbt/zinc/tree/v1.12.0",
      "org.scala-sbt:compiler-interface:1.12.0"
    ),
    ApacheWithoutNotice(
      "https://github.com/Iltotore/iron/tree/v3.3.1",
      "io.github.iltotore:iron:3.3.1"
    ),
    ApacheWithoutNotice(
      "https://github.com/Log4s/log4s/tree/v1.10.0",
      "org.log4s:log4s:1.10.0"
    ),
    ApacheWithoutNotice(
      "https://github.com/ethlo/itu/tree/v1.14.0",
      "com.ethlo.time:itu:1.14.0"
    ),
    ApacheWithoutNotice(
      "https://github.com/getkyo/kyo/tree/v1.0.0-RC7",
      "io.getkyo:*:1.0.0-RC7"
    ),
    ApacheWithoutNotice(
      "https://github.com/scala-js/scala-js-logging/tree/v1.2.0",
      "org.scala-js:scalajs-logging:1.2.0"
    ),
    ApacheWithoutNotice(
      "https://github.com/scala-js/scala-js-macrotask-executor/tree/v1.1.1",
      "org.scala-js:scala-js-macrotask-executor:1.1.1"
    ),
    ApacheWithoutNotice(
      "https://github.com/softwaremill/magnolia/tree/scala3-v1.3.24",
      "com.softwaremill.magnolia1_3:magnolia:1.3.24"
    ),
    ApacheWithoutNotice(
      "https://github.com/softwaremill/sttp/tree/v4.1.0",
      "com.softwaremill.sttp.client4:*:4.1.0"
    ),
    ApacheWithoutNotice(
      "https://github.com/softwaremill/sttp-ai/tree/v0.12.0",
      "com.softwaremill.sttp.ai:*:0.12.0"
    ),
    ApacheWithoutNotice(
      "https://github.com/softwaremill/sttp-apispec/tree/v0.12.0",
      "com.softwaremill.sttp.apispec:*:0.12.0"
    ),
    ApacheWithoutNotice(
      "https://github.com/softwaremill/sttp-model/tree/v1.9.0",
      "com.softwaremill.sttp.model:*:1.9.0"
    ),
    ApacheWithoutNotice(
      "https://github.com/softwaremill/sttp-shared/tree/v1.6.0",
      "com.softwaremill.sttp.shared:*:1.6.0"
    ),
    ApacheWithoutNotice(
      "https://github.com/softwaremill/tapir/tree/v1.14.0",
      "com.softwaremill.sttp.tapir:*:1.14.0"
    ),
    ApacheWithoutNotice(
      "https://github.com/twitter/hpack/tree/hpack-parent-1.0.2",
      "com.twitter:hpack:1.0.2"
    ),
    ApacheWithoutNotice(
      "https://github.com/typelevel/jawn-fs2/tree/v2.6.0",
      "org.typelevel:jawn-fs2:2.6.0"
    ),
    ApacheWithoutNotice(
      "https://github.com/typelevel/literally/tree/v1.2.0",
      "org.typelevel:literally:1.2.0"
    ),
    ApacheWithoutNotice(
      "https://github.com/typelevel/log4cats/tree/v2.8.0",
      "org.typelevel:log4cats-*:2.8.0"
    ),
    ApacheWithoutNotice(
      "https://bitbucket.org/snakeyaml/snakeyaml/src/snakeyaml-2.3",
      "org.yaml:snakeyaml:2.3"
    )
  )

  // THIRD-PARTY-NOTICES.md covers what this repository vendors.
  private val coveredElsewhere = Set("dev.marcel", "io.github.felipehummel")

  private enum LicenseFamily:
    case Apache, Permissive

  private val licenseFamilies: Map[String, LicenseFamily] =
    Seq(
      "Apache-2.0",
      "Apache 2.0",
      "Apache License 2.0",
      "Apache License Version 2.0",
      "Apache License, Version 2.0",
      "The Apache Software License, Version 2.0"
    ).map(_ -> LicenseFamily.Apache).toMap ++
      Seq(
        "BSD",
        "BSD 3-Clause License",
        "BSD 3-clause",
        "BSD New",
        "BSD-3",
        "BSD-3-Clause",
        "ISC",
        "MIT",
        "MIT License",
        "MIT-0",
        "The MIT License",
        "The MIT License (MIT)"
      ).map(_ -> LicenseFamily.Permissive)

  private val scalaSuffix = "(_sjs1)?_(3|2\\.13)$".r
  private val noticeEntry = "(?i)(.*/)?[^/]*(license|licence|copying|notice)[^/]*".r
  private val codeEntry = ".*\\.(class|tasty|sjsir|scala|java)$".r
  private val licenseFileName = "(?i)(license|licence|copying)(\\.(txt|md))?".r
  private val noticeFileName = "(?i)notice(\\.(txt|md))?".r

  private final case class PackagedText(path: String, text: String)

  private final case class Library(
      organization: String,
      artifact: String,
      version: String,
      licenseNames: Seq[String],
      packagedTexts: Seq[PackagedText]
  ):
    def name: String = s"$organization:$artifact"
    def coordinates: String = s"$name:$version"

    def allLicenses: String =
      val packed = records.flatMap(_.packedCodeLicenses)
      val own = licenseNames.mkString(", ")
      if packed.isEmpty then own else packed.mkString(s"$own; contains code under ", ", ", "")

    def matches(coordinateGlob: String): Boolean = GlobFilter(coordinateGlob).accept(coordinates)

    def records: Seq[UpstreamRecord] =
      upstreamRecords.filter(_.coordinateGlobs.exists(matches))

    def copiedTextDirectories: Seq[String] =
      records.collect {
        case copied: CopiedTexts => copied.textDirectory
        case copied: CopiedTextsWithPackedCode => copied.textDirectory
      }

    def packagesItsOwn(fileName: Regex): Boolean =
      val ownDirectories = Set(
        "",
        "META-INF/",
        s"META-INF/$artifact/",
        s"META-INF/maven/$organization/$artifact/"
      )
      packagedTexts.exists { packaged =>
        val (directory, name) = packaged.path.splitAt(packaged.path.lastIndexOf('/') + 1)
        ownDirectories(directory) && fileName.matches(name)
      }

  private enum Problem:
    case LicenseUnknown(library: Library)
    case NoticeUnknown(library: Library)
    case CoversNothing(coordinateGlob: String, record: UpstreamRecord)

    def instruction: String = this match
      case LicenseUnknown(library) =>
        s"""${library.coordinates} (${library.licenseNames.mkString(", ")}): license unknown.
           |  If it is Apache 2.0 or a permissive license, add its name to licenseFamilies.
           |  Otherwise find out first whether apps can contain this library.""".stripMargin
      case NoticeUnknown(library) =>
        s"""${library.coordinates} (${library.licenseNames.mkString(", ")}): notice unknown.
           |  Read the license and notice files its project publishes for this release, and the
           |  headers in its sources jar, which can carry the license of code from others.
           |  Copy them to framework/third-party-licenses and add CopiedTexts to upstreamRecords,
           |  or CopiedTextsWithPackedCode when the library packs code under other licenses.
           |  An Apache library with neither goes there as ApacheWithoutNotice.""".stripMargin
      case CoversNothing(coordinateGlob, record) =>
        s"""$coordinateGlob: no library matches.
           |  After an upgrade, compare the files and source headers of the new release with
           |  ${record.newestReleaseUrl} and update the entry.
           |  Otherwise remove it, and its texts when nothing else uses them.""".stripMargin

  private def librariesOf(report: UpdateReport, apacheText: String): Seq[Library] =
    report.configurations
      .filter(_.configuration.name == "runtime")
      .flatMap(_.modules)
      .filterNot(module => module.evicted || coveredElsewhere(module.module.organization))
      .map { module =>
        val id = module.module
        val jars = module.artifacts.map(_._2).filter(_.getName.endsWith(".jar"))
        Library(
          id.organization,
          scalaSuffix.replaceFirstIn(id.name, ""),
          id.revision,
          module.licenses.map(_._1).distinct,
          jars.flatMap(packagedTexts).filter(packaged => words(packaged.text) != words(apacheText))
        )
      }

  private def packagedTexts(jar: File): Seq[PackagedText] =
    Using.resource(new ZipFile(jar)) { zip =>
      zip.entries.asScala
        .filterNot(entry => entry.isDirectory || codeEntry.matches(entry.getName))
        .filter(entry => noticeEntry.matches(entry.getName))
        .map { entry =>
          PackagedText(entry.getName, tidy(decoded(zip.getInputStream(entry).readAllBytes())))
        }
        .toList
    }

  private def decoded(text: Array[Byte]): String =
    try UTF_8.newDecoder().decode(ByteBuffer.wrap(text)).toString
    catch case _: CharacterCodingException => new String(text, ISO_8859_1)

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

  private def problemOf(library: Library): Option[Problem] =
    val families = library.licenseNames.flatMap(licenseFamilies.get)
    def isNoticeKnown(family: LicenseFamily): Boolean =
      val requiredFileName = family match
        case LicenseFamily.Apache => noticeFileName
        case LicenseFamily.Permissive => licenseFileName
      library.packagesItsOwn(requiredFileName) || library.records.exists {
        case _: CopiedTexts | _: CopiedTextsWithPackedCode => true
        case _: ApacheWithoutNotice => family == LicenseFamily.Apache
      }
    if families.isEmpty || families.size < library.licenseNames.size then
      Some(Problem.LicenseUnknown(library))
    else Option.unless(families.forall(isNoticeKnown))(Problem.NoticeUnknown(library))

  private def problemsOf(libraries: Seq[Library]): Seq[Problem] =
    val unused =
      for
        record <- upstreamRecords
        coordinateGlob <- record.coordinateGlobs
        if !libraries.exists(_.matches(coordinateGlob))
      yield Problem.CoversNothing(coordinateGlob, record)
    (libraries.flatMap(problemOf) ++ unused).distinctBy(_.instruction)

  private def render(libraries: Seq[Library], apacheText: String, upstreamTexts: File): String =
    val texts = libraries.flatMap { library =>
      val copied =
        library.copiedTextDirectories.map(directory => upstreamText(upstreamTexts / directory))
      (library.packagedTexts.map(_.text) ++ copied).map(_ -> library.name)
    }
    val list = libraries
      .map(library => s"- ${library.name} ${library.version}: ${library.allLicenses}")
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
      val apacheText = IO.read(root / "LICENSES/Apache-2.0.txt")
      val libraries = Seq(
        (LocalProject("frameworkJVM") / update).value,
        (LocalProject("frameworkJS") / update).value,
        (LocalProject("marcelCli") / update).value
      ).flatMap(librariesOf(_, apacheText))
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
          apacheText,
          root / "framework/third-party-licenses"
        )
      )
      target
    }
  )
