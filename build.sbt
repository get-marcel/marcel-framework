import FrameworkBuild.*

buildWideSettings

lazy val frameworkJVM = project.in(file("framework/jvm")).settings(frameworkJvmSettings)

lazy val frameworkJS = project
  .in(file("framework/js"))
  .enablePlugins(ScalaJSPlugin)
  .settings(frameworkJsSettings)

lazy val frameworkTests = project
  .in(file("framework/test"))
  .dependsOn(frameworkJVM)
  .settings(
    scalacOptions ++= strictOptions,
    flatLayout(
      main = Nil,
      test = Seq("framework/test", "framework/test-shared", "framework/test-support")
    ),
    jvmSpecSettings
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

lazy val scalaComplexity =
  project.in(file("scripts/complexity")).settings(scalaComplexitySettings)

lazy val skillBlocks = project
  .in(file("framework/scripts/.skill-snippets/skillblocks"))
  .settings(skillBlocksSettings)

lazy val root = project
  .in(file("."))
  .aggregate(
    frameworkJVM,
    frameworkJS,
    frameworkTests,
    marcelCli,
    contractsGenerator,
    pageModelNavigationBrowser,
    nativeInputFeedbackBrowser,
    scalaComplexity,
    skillBlocks
  )
  .settings(publish / skip := true, scalafmtOnly / aggregate := false)
