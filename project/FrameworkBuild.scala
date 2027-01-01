import java.io.File.pathSeparator
import java.nio.file.{Files, StandardCopyOption}

import org.scalajs.linker.interface.ModuleKind
import org.scalajs.sbtplugin.ScalaJSPlugin
import org.scalajs.sbtplugin.ScalaJSPlugin.autoImport.*
import sbt.{given, *}
import sbt.Keys.*
import sbt.complete.DefaultParsers.{Space, SpaceClass, StringBasic, token}
import sbt.complete.Parser
import sbt.internal.util.MessageOnlyException
import sbtassembly.AssemblyPlugin.autoImport.*
import xsbti.{FileConverter, HashedVirtualFileRef}

import scala.concurrent.duration.*

/** Settings of the framework's sbt projects, which `build.sbt` declares as `frameworkJVM`,
  * `frameworkJS` and `marcelCli`. Repositories that carry a copy of the framework share this file.
  */
object FrameworkBuild:
  val circeVersion = "0.14.17"
  val catsEffectVersion = "3.7.1"
  // `framework/vendor/README.md` says what the patch does and when to drop it.
  val patchedCatsEffectVersion = "3.7.1.1-marcel"
  val fs2Version = "3.13.0"
  val http4sVersion = "0.23.38"
  val tapirVersion = "1.14.0"
  val apispecVersion = "0.12.0"
  val sttpAiVersion = "0.12.0"
  val awsSdkVersion = "2.45.1"
  val nettyVersion = "4.1.133.Final"
  val munit = "org.scalameta" %% "munit" % "1.0.0"

  val strictOptions = Seq(
    "-deprecation",
    "-feature",
    "-unchecked",
    "-Wconf:any:error",
    "-Wunused:all",
    "-Wimplausible-patterns",
    "-Wvalue-discard",
    "-Wnonunit-statement",
    "-Wshadow:all",
    "-Xcheck-macros"
  )

  def sourcesIn(directories: String*): Def.Initialize[Seq[File]] =
    Def.setting(directories.map((ThisBuild / baseDirectory).value / _))

  // Test directories may sit inside a main directory; Compile skips them.
  def flatLayout(main: Seq[String], test: Seq[String]): Seq[Setting[?]] = Seq(
    Compile / unmanagedSourceDirectories := sourcesIn(main*).value,
    Test / unmanagedSourceDirectories := sourcesIn(test*).value,
    Compile / unmanagedResourceDirectories := Nil,
    Test / unmanagedResourceDirectories := Nil,
    Compile / unmanagedSources / excludeFilter := {
      val testDirectories = sourcesIn(test*).value.map(_.toPath)
      HiddenFileFilter || new SimpleFileFilter(file =>
        testDirectories.exists(file.toPath.startsWith)
      )
    },
    Test / unmanagedSources / excludeFilter := HiddenFileFilter
  )

  def classpathString(classpath: Classpath, converter: FileConverter): String =
    classpath
      .map(entry => converter.toPath(entry.data).toString)
      .mkString(pathSeparator)

  val runtimeClasspathFile = taskKey[File](
    "Writes target/<project>.classpath and .java-home so scripts run the JDK sbt used."
  )

  // Scripts read these files while another call may rewrite them.
  def replaceAtomically(file: File, content: String): Unit =
    IO.createDirectory(file.getParentFile)
    val staged = Files.createTempFile(file.getParentFile.toPath, file.getName, ".tmp")
    IO.write(staged.toFile, content)
    Files.move(
      staged,
      file.toPath,
      StandardCopyOption.ATOMIC_MOVE,
      StandardCopyOption.REPLACE_EXISTING
    )

  val runtimeClasspathSettings = Seq(
    runtimeClasspathFile := Def.uncached {
      val targetDirectory = (ThisBuild / baseDirectory).value / "target"
      val projectId = thisProject.value.id
      replaceAtomically(targetDirectory / s"$projectId.java-home", sys.props("java.home"))
      val written = targetDirectory / s"$projectId.classpath"
      replaceAtomically(
        written,
        classpathString((Runtime / fullClasspath).value, fileConverter.value)
      )
      written
    }
  )

  val forkedTestsAtRoot = Seq(
    Test / fork := true,
    Test / testForkedParallel := false,
    Test / javaOptions += "-Xss4m",
    // Scripts that specs start must not wait on the busy sbt server.
    Test / envVars += "MARCEL_SBT_BATCH" -> "1",
    Test / forkOptions := Def.uncached(
      (Test / forkOptions).value.withWorkingDirectory((ThisBuild / baseDirectory).value)
    )
  )

  val tyrianVersion = "0.14.0"
  val snabbdomVersion = "0.4.1-marcel.2"

  val commonFrameworkSettings = Seq(
    name := "marcel-framework",
    licenses := Seq("FSL-1.1-ALv2" -> uri("https://spdx.org/licenses/FSL-1.1-ALv2.html")),
    scalacOptions ++= strictOptions,
    libraryDependencies ++= Seq(
      "io.circe" %% "circe-core" % circeVersion,
      "io.circe" %% "circe-parser" % circeVersion,
      "io.github.iltotore" %% "iron" % "3.3.1"
    ),
    // Scaladoc misses Tyrian links; shared/ and jvm/ repeat source paths.
    Compile / packageDoc / publishArtifact := false,
    Compile / packageSrc / publishArtifact := false
  )

  private val sqliteJdbc = "org.xerial" % "sqlite-jdbc" % "3.53.2.0"
  private val brotli4jVersion = "1.24.0"
  private val kyoVersion = "1.0.0-RC7"

  // kyo's pom lists a GPL benchmark tool by mistake.
  private val kyoExclusions =
    Seq(ExclusionRule("org.openjdk.jmh"), ExclusionRule("com.lihaoyi", "pprint_3"))

  // Rendering uses none; time zone and locale data add 2 MB to each bundle.
  private val kyoBrowserExclusions = Seq(
    ExclusionRule("io.getkyo", "kyo-net_sjs1_3"),
    ExclusionRule("io.getkyo", "kyo-pod_sjs1_3"),
    ExclusionRule("com.lihaoyi", "pprint_sjs1_3"),
    ExclusionRule("org.scala-js", "scalajs-java-logging_sjs1_2.13"),
    ExclusionRule("io.github.cquiroz", "scala-java-time_sjs1_3"),
    ExclusionRule("io.github.cquiroz", "scala-java-time-tzdb_sjs1_3"),
    ExclusionRule("io.github.cquiroz", "locales-full-currencies-db_sjs1_3"),
    ExclusionRule("io.github.cquiroz", "locales-full-db_sjs1_3")
  )

  // All that the AWS SDK brings too: Netty's modules must be of one version.
  private val nettyModules = Seq(
    "netty-buffer",
    "netty-codec",
    "netty-codec-http",
    "netty-codec-http2",
    "netty-common",
    "netty-handler",
    "netty-resolver",
    "netty-transport",
    "netty-transport-classes-epoll",
    "netty-transport-native-unix-common"
  )

  val frameworkJvmSettings = Def.settings(
    commonFrameworkSettings,
    flatLayout(main = Seq("framework/shared", "framework/jvm"), test = Nil),
    runtimeClasspathSettings,
    Compile / unmanagedResourceDirectories :=
      sourcesIn("framework/jvm/resources", "framework/shared/resources").value,
    libraryDependencies ++= Seq(
      "org.typelevel" %% "cats-effect" % patchedCatsEffectVersion,
      "co.fs2" %% "fs2-core" % fs2Version,
      "co.fs2" %% "fs2-io" % fs2Version,
      "com.github.f4b6a3" % "uuid-creator" % "6.1.1",
      "org.http4s" %% "http4s-server" % http4sVersion,
      "org.http4s" %% "http4s-circe" % http4sVersion,
      "org.http4s" %% "http4s-dsl" % http4sVersion,
      "org.mindrot" % "jbcrypt" % "0.4",
      "com.auth0" % "java-jwt" % "4.5.2",
      "software.amazon.awssdk" % "s3" % awsSdkVersion,
      "software.amazon.awssdk" % "url-connection-client" % awsSdkVersion,
      sqliteJdbc,
      ("io.getkyo" %% "kyo-sql-sqlite-driver" % kyoVersion).excludeAll(kyoExclusions*),
      // Email bodies only: keeps ScalaTags out of the browser bundle.
      "com.lihaoyi" %% "scalatags" % "0.13.1",
      "org.jsoup" % "jsoup" % "1.22.2",
      // Tapir stays JVM-only; keep its version compatible with the pins above.
      "com.softwaremill.sttp.tapir" %% "tapir-core" % tapirVersion,
      "com.softwaremill.sttp.tapir" %% "tapir-http4s-server" % tapirVersion,
      "com.softwaremill.sttp.tapir" %% "tapir-json-circe" % tapirVersion,
      "com.softwaremill.sttp.tapir" %% "tapir-apispec-docs" % tapirVersion,
      "com.softwaremill.sttp.apispec" %% "jsonschema-circe" % apispecVersion,
      "io.circe" %% "circe-generic" % circeVersion,
      // Keep sttp-ai on the tapir and circe versions pinned above.
      "com.softwaremill.sttp.ai" %% "claude" % sttpAiVersion,
      "com.softwaremill.sttp.ai" %% "openai" % sttpAiVersion
    ),
    libraryDependencies ++= nettyModules.map("io.netty" % _ % nettyVersion)
  )

  val frameworkJsSettings = Def.settings(
    commonFrameworkSettings,
    flatLayout(
      main = Seq("framework/shared", "framework/js"),
      test = Seq("framework/test-js", "framework/test-shared")
    ),
    Compile / unmanagedResourceDirectories := sourcesIn("framework/shared/resources").value,
    Test / jsEnv := Def.uncached(
      new org.scalajs.jsenv.nodejs.NodeJSEnv(
        org.scalajs.jsenv.nodejs.NodeJSEnv
          .Config()
          .withArgs(
            List(
              "--require",
              ((ThisBuild / baseDirectory).value / "framework/jvm/resources/marcel-ui/runtime.js").getAbsolutePath
            )
          )
      )
    ),
    libraryDependencies ++= Seq(
      ("io.indigoengine" %% "tyrian-io" % tyrianVersion)
        .exclude("io.github.buntec", "scala-js-snabbdom_sjs1_3"),
      "io.github.felipehummel" %% "scala-js-snabbdom" % snabbdomVersion,
      "io.github.cquiroz" %% "scala-java-time" % "2.6.0",
      ("io.getkyo" %% "kyo-sql" % kyoVersion).excludeAll((kyoExclusions ++ kyoBrowserExclusions)*),
      munit % Test,
      "org.typelevel" %% "cats-effect-testkit" % catsEffectVersion % Test
    )
  )

  // Scala.js builds of frameworkJVM's libraries must stay off this classpath.
  val frameworkViewsSettings = Def.settings(
    commonFrameworkSettings,
    name := "marcel-framework-views",
    flatLayout(main = Seq("framework/js", "framework/views"), test = Nil),
    Compile / unmanagedSources / excludeFilter := {
      val browserHalves =
        sourcesIn("framework/js/platform", "framework/js/i18n/AmbientMessages.scala").value
          .map(_.toPath)
      HiddenFileFilter || new SimpleFileFilter(file => browserHalves.exists(file.toPath.startsWith))
    },
    libraryDependencies ++= Seq(
      "io.indigoengine" % "tyrian_sjs1_3" % tyrianVersion,
      "io.indigoengine" % "tyrian-io_sjs1_3" % tyrianVersion,
      "io.indigoengine" % "tyrian-tags_sjs1_3" % tyrianVersion,
      "io.github.felipehummel" % "scala-js-snabbdom_sjs1_3" % snabbdomVersion,
      "org.scala-js" % "scalajs-dom_sjs1_3" % "2.8.0",
      "org.scala-js" % "scalajs-library_2.13" % scalaJSVersion
    ).map(_.excludeAll(ExclusionRule("*", "*")))
  )

  /** What compiles and runs JVM specs that use the helpers in `framework/test-support`. */
  val jvmSpecSettings = Def.settings(
    forkedTestsAtRoot,
    Test / unmanagedResourceDirectories := sourcesIn("framework/test/resources").value,
    // The forked test worker loads classes itself; java.class.path omits them.
    Test / envVars ++= Def.uncached(
      Map(
        "MARCEL_TEST_CLASSPATH" ->
          classpathString((Test / fullClasspath).value, fileConverter.value)
      )
    ),
    Test / envVars += "MARCEL_STRICT_SCALAC_OPTIONS" -> strictOptions.mkString("\n"),
    libraryDependencies ++= Seq(
      munit % Test,
      "org.scala-lang" %% "scala3-compiler" % scalaVersion.value % Test,
      "org.scalameta" %% "munit-scalacheck" % "1.0.0" % Test,
      "org.typelevel" %% "munit-cats-effect" % "2.0.0" % Test,
      "org.typelevel" %% "cats-effect-testkit" % catsEffectVersion % Test,
      "com.networknt" % "json-schema-validator" % "1.5.9" % Test,
      // Schema patterns must match browsers' ECMA-262 semantics.
      "org.jruby.joni" % "joni" % "2.2.6" % Test,
      "org.htmlunit" % "htmlunit-cssparser" % "4.4.0" % Test
    )
  )

  def browserFixture(id: String, directory: String): Project =
    Project(id, file(s"tools/$directory"))
      .enablePlugins(ScalaJSPlugin)
      .dependsOn(LocalProject("frameworkJS"))
      .settings(
        scalacOptions ++= strictOptions,
        flatLayout(main = Seq(s"tools/$directory"), test = Nil),
        scalaJSLinkerConfig ~= (_.withModuleKind(ModuleKind.NoModule)),
        Compile / fastLinkJS / scalaJSLinkerOutputDirectory :=
          (ThisBuild / baseDirectory).value / "target" / directory
      )

  val frameworkClasspath = taskKey[String]("The framework JVM dependency classpath.")

  // The encoder is native code, and one CLI jar serves every platform.
  private val sdkPlatforms = Seq("linux-x86_64", "linux-aarch64", "osx-x86_64", "osx-aarch64")

  val marcelCliSettings = Def.settings(
    scalacOptions ++=
      Seq("-deprecation", "-feature", "-unchecked", "-Wconf:any:error", "-Wunused:all"),
    // scalac 3.9.0 ImportSuggestions crashes on the deps-free framework jar.
    Test / scalacOptions += "-Ximport-suggestion-timeout:0",
    flatLayout(main = Seq("marcel-cli"), test = Seq("marcel-cli/test")),
    // Fixtures are data: some are Scala files of an app that is not here.
    Test / unmanagedSources / excludeFilter := {
      val fixtures = sourcesIn("marcel-cli/test/fixtures").value.map(_.toPath)
      HiddenFileFilter || new SimpleFileFilter(file => fixtures.exists(file.toPath.startsWith))
    },
    Compile / unmanagedJars += Def.uncached {
      val jar = baseDirectory.value / ".lib" / "marcel-framework-jvm.jar"
      if !jar.isFile then
        throw MessageOnlyException(s"$jar is missing: run bash marcel-cli/ensure-framework-jar.sh")
      Attributed.blank[HashedVirtualFileRef](fileConverter.value.toVirtualFile(jar.toPath))
    },
    libraryDependencies ++= Seq(
      "io.circe" %% "circe-core" % circeVersion,
      "io.circe" %% "circe-parser" % circeVersion,
      "org.scala-lang" %% "scala3-tasty-inspector" % scalaVersion.value,
      "com.networknt" % "json-schema-validator" % "2.0.4",
      "org.scalameta" %% "scalameta" % "4.17.3",
      "org.scala-js" % "scalajs-linker_2.13" % scalaJSVersion,
      "com.aayushatharva.brotli4j" % "brotli4j" % brotli4jVersion,
      sqliteJdbc,
      munit % Test
    ) ++ sdkPlatforms.map(platform =>
      "com.aayushatharva.brotli4j" % s"native-$platform" % brotli4jVersion
    ),
    frameworkClasspath := Def.uncached(
      classpathString(
        (LocalProject("frameworkJVM") / Compile / dependencyClasspath).value,
        fileConverter.value
      )
    ),
    forkedTestsAtRoot,
    Test / envVars += "MARCEL_FRAMEWORK_CLASSPATH" -> frameworkClasspath.value,
    Compile / mainClass := Some("marcel.cli.Main"),
    runtimeClasspathSettings,
    assembly / assemblyOutputPath :=
      (ThisBuild / baseDirectory).value / "target" / "marcel-cli.jar",
    assembly / assemblyMergeStrategy := {
      case "module-info.class" => MergeStrategy.discard
      case path if path.endsWith("/module-info.class") => MergeStrategy.discard
      case other => (assembly / assemblyMergeStrategy).value(other)
    }
  )

  val skillBlocksSettings = Def.settings(
    scalacOptions ++= Seq("-deprecation", "-feature", "-unchecked", "-Werror", "-Wunused:all"),
    flatLayout(
      main = Seq("framework/scripts/.skill-snippets/skillblocks"),
      test = Seq("framework/scripts/.skill-snippets/skillblocks/test")
    ),
    runtimeClasspathSettings,
    libraryDependencies ++= Seq("org.commonmark" % "commonmark" % "0.30.1", munit % Test)
  )

  val scalaComplexitySettings = Def.settings(
    Compile / unmanagedSources := sourcesIn("scripts/ScalaComplexity.scala").value,
    Compile / unmanagedResourceDirectories := Nil,
    run / fork := true,
    run / baseDirectory := (ThisBuild / baseDirectory).value,
    libraryDependencies += "org.scalameta" %% "scalameta" % "4.17.3"
  )

  val contractsGeneratorDependencies = Seq(
    "com.softwaremill.sttp.tapir" %% "tapir-openapi-docs" % tapirVersion,
    "com.softwaremill.sttp.apispec" %% "openapi-circe" % apispecVersion
  )

  private val frameworkProjects: Seq[ProjectReference] =
    Seq("frameworkJVM", "frameworkJS", "frameworkViews").map(LocalProject(_))

  // framework-version.sh owns the version text and its resource directory.
  def frameworkVersioning(version: String, resourceDirectory: File): Seq[Setting[?]] =
    frameworkProjects.flatMap { framework =>
      Seq(
        framework / Keys.version := version,
        framework / Compile / unmanagedResourceDirectories += resourceDirectory
      )
    }

  def frameworkProject(platform: String): ProjectReference = platform match
    case "jvm" => LocalProject("frameworkJVM")
    case "js" => LocalProject("frameworkJS")
    case other => sys.error(s"unknown framework platform '$other' (expected jvm or js)")

  // Double-quoted arguments may hold spaces.
  def quotableArguments(usage: String): Parser[Seq[String]] =
    (token(Space) ~> token(StringBasic, usage)).* <~ SpaceClass.*

  val packageUsage = "<jvm|js> <version> <resource dir> <jar>"
  // appendWithoutSession replaces earlier appends, so each command appends once.
  val frameworkPackage = Command("frameworkPackage")(_ => quotableArguments(packageUsage)) {
    case (state, Seq(platform, version, resourceDirectory, jar)) =>
      val versioned = Project
        .extract(state)
        .appendWithoutSession(frameworkVersioning(version, file(resourceDirectory)), state)
      val extracted = Project.extract(versioned)
      val (_, packaged) =
        extracted.runTask(frameworkProject(platform) / Compile / packageBin, versioned)
      val target = file(jar).toPath
      val source = extracted.get(fileConverter).toPath(packaged)
      Files.copy(source, target, StandardCopyOption.REPLACE_EXISTING)
      target.toFile.setWritable(true)
      state
    case (_, arguments) => sys.error(s"usage: frameworkPackage $packageUsage (got $arguments)")
  }

  val publishUsage = "<version> <resource dir> local <ivy home> | maven <dir>"
  val frameworkPublish = Command("frameworkPublish")(_ => quotableArguments(publishUsage)) {
    case (state, Seq(version, resourceDirectory, kind, location)) =>
      val (task, destination) = kind match
        case "local" =>
          publishLocal -> frameworkProjects.map(framework =>
            framework / ivyPaths :=
              IvyPaths((framework / baseDirectory).value.toString, Some(location))
          )
        case "maven" =>
          val repository =
            Resolver.file("marcel-framework", file(location))(using Resolver.mavenStylePatterns)
          publish -> frameworkProjects.map(framework => framework / publishTo := Some(repository))
        case other => sys.error(s"frameworkPublish: unknown destination kind '$other'")
      val published = Project
        .extract(state)
        .appendWithoutSession(
          frameworkVersioning(version, file(resourceDirectory)) ++ destination,
          state
        )
      val extracted = Project.extract(published)
      frameworkProjects.foreach(framework => extracted.runTask(framework / task, published))
      state
    case (_, arguments) => sys.error(s"usage: frameworkPublish $publishUsage (got $arguments)")
  }

  /** Settings for the whole build; `build.sbt` lists them once at the top level. */
  val buildWideSettings = Def.settings(
    ThisBuild / scalaVersion := "3.9.0",
    ThisBuild / sourcesInBase := false,
    ThisBuild / organization := "dev.marcel",
    ThisBuild / scalacOptions += "-java-output-version:25",
    Global / serverIdleTimeout := Some(60.minutes),
    Global / onLoad := (Global / onLoad).value.andThen { state =>
      val javaVersion = sys.props("java.specification.version").toInt
      if javaVersion < 25 then sys.error(s"Marcel needs JDK 25 or newer; this is JDK $javaVersion")
      state
    },
    ThisBuild / resolvers += "framework-vendor" at
      ((ThisBuild / baseDirectory).value / "framework" / "vendor" / "maven").toURI.toString,
    commands ++= Seq(frameworkPackage, frameworkPublish)
  )
