import FrameworkBuild.*

buildWideSettings

// Set MARCEL_COVERAGE_OUT only to measure: it instruments the framework jar.
val coverageSettings = Compile / scalacOptions ++= Def.uncached {
  sys.env.get("MARCEL_COVERAGE_OUT").toSeq.flatMap { out =>
    Seq(
      s"-coverage-out:$out/frameworkJVM",
      s"-sourceroot:${(ThisBuild / baseDirectory).value}",
      "-Wconf:msg=Skipping coverage instrumentation:s"
    )
  }
}

lazy val frameworkJVM =
  project.in(file("framework/jvm")).settings(frameworkJvmSettings, coverageSettings)

lazy val frameworkJS = project
  .in(file("framework/js"))
  .enablePlugins(ScalaJSPlugin)
  .settings(frameworkJsSettings)

lazy val frameworkViews = project
  .in(file("framework/views"))
  .dependsOn(frameworkJVM)
  .settings(frameworkViewsSettings)

lazy val frameworkTests = project
  .in(file("framework/test"))
  .dependsOn(frameworkJVM, frameworkViews)
  .settings(
    scalacOptions ++= strictOptions,
    flatLayout(
      main = Nil,
      test = Seq("framework/test", "framework/test-shared", "framework/test-support")
    ),
    jvmSpecSettings,
    Test / run / fork := true
  )

lazy val marcelCli = project.in(file("marcel-cli")).settings(marcelCliSettings)

lazy val contractsGenerator = project
  .in(file("tools/contracts-generator"))
  .dependsOn(frameworkJVM)
  .settings(
    scalacOptions ++= strictOptions,
    flatLayout(main = Seq("tools/contracts-generator"), test = Nil),
    Compile / mainClass := Some("marcel.contracts.GenerateAppServedContract"),
    run / fork := true,
    libraryDependencies ++= contractsGeneratorDependencies
  )

lazy val pageModelNavigationBrowser =
  browserFixture("pageModelNavigationBrowser", "page-model-navigation-browser")

lazy val nativeInputFeedbackBrowser =
  browserFixture("nativeInputFeedbackBrowser", "native-input-feedback-browser")

lazy val serverPageBrowser = browserFixture("serverPageBrowser", "server-page-browser")

lazy val pageFocusBrowser = browserFixture("pageFocusBrowser", "page-focus-browser")

lazy val scalaComplexity =
  project.in(file("scripts/complexity")).settings(scalaComplexitySettings)

lazy val coverageReport = project
  .in(file("scripts/coverage"))
  .settings(
    Compile / unmanagedSources := sourcesIn("scripts/genCoverageReport.scala").value,
    Test / unmanagedSources := sourcesIn("scripts/SourceFileCoberturaXmlWriterSpec.scala").value,
    Compile / unmanagedResourceDirectories := Nil,
    Test / unmanagedResourceDirectories := Nil,
    run / fork := true,
    run / baseDirectory := (ThisBuild / baseDirectory).value,
    libraryDependencies ++= Seq(
      "org.scoverage" %% "scalac-scoverage-reporter" % "2.5.2",
      munit % Test
    )
  )

lazy val skillBlocks = project
  .in(file("framework/scripts/.skill-snippets/skillblocks"))
  .settings(skillBlocksSettings)

lazy val root = project
  .in(file("."))
  .aggregate(
    frameworkJVM,
    frameworkJS,
    frameworkViews,
    frameworkTests,
    marcelCli,
    contractsGenerator,
    pageModelNavigationBrowser,
    nativeInputFeedbackBrowser,
    serverPageBrowser,
    pageFocusBrowser,
    scalaComplexity,
    coverageReport,
    skillBlocks
  )
  .settings(
    publish / skip := true,
    scalafmtOnly / aggregate := false,
    ThirdPartyLibraries.settings
  )
