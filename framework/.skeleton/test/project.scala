//> using target.platform jvm
//> using options "-java-output-version:21" "-deprecation" "-feature" "-unchecked" "-Wconf:any:error" "-Wconf:msg=unused import&src=(^|/)(shared/(Commands|Entities)|MarcelContractPending[A-Za-z]*)\\.scala$:s" "-Wunused:all" "-Wimplausible-patterns" "-Wvalue-discard" "-Wnonunit-statement" "-Wsafe-init" "-Wshadow:all" "-Xcheck-macros"
//> using dep "org.scalameta::munit::1.0.0"
//> using dep "org.typelevel::munit-cats-effect::2.0.0"

// Source dirs are passed on the CLI — scala-cli has no //> using source directive.
// Run from app root:  scala-cli test . --platform jvm
//
// This scope runs the SCENARIO tests too (`test/ScenarioSpec.scala`): `MarcelSimulator` and the
// typed scenario DSL live in the framework JVM jar that `jvm/project.scala` already puts on this
// classpath, and munit-cats-effect above is what runs their `IO`. Nothing else to declare.
// The publish gate runs this exact command, so a red scenario blocks the app update.
