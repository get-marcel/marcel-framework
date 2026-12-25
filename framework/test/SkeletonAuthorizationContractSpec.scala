package marcel.test

import munit.FunSuite

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}

/** Guards the generated-app authorization contract shipped in `framework/.skeleton`.
  *
  * These are file-level checks because the skeleton is the initial checkpoint of every new app. If
  * these strings drift, newly created apps can silently lose the explicit policy surface even
  * though the framework itself still compiles.
  */
class SkeletonAuthorizationContractSpec extends FunSuite:

  private val repoRoot: Path =
    val cwd = Paths.get("").toAbsolutePath
    if Files.exists(cwd.resolve("framework/.skeleton/shared/Access.scala")) then cwd
    else fail(s"could not resolve repo root from cwd=$cwd")

  private def skeleton(path: String): String =
    Files.readString(repoRoot.resolve(s"framework/.skeleton/$path"), StandardCharsets.UTF_8)

  test("skeleton wires AppReadPolicy into AppMain"):
    val text = skeleton("jvm/AppMain.scala")
    assert(
      text.contains("override val readPolicy: ReadPolicy.Aux[Schema, AuthContext] = AppReadPolicy"),
      "generated AppMain must expose AppReadPolicy to server /__marcel/db and websocket routes"
    )

  test("skeleton Access.scala starts with an explicit exhaustive read policy"):
    val text = skeleton("shared/Access.scala")
    assert(
      text.contains("object AppReadPolicy extends ReadPolicy[Schema]"),
      "generated apps must have an AppReadPolicy object"
    )
    assert(
      text.contains("def rules: ReadRules[Schema, AuthContext] ="),
      "AppReadPolicy must declare rules explicitly"
    )
    assert(
      text.contains("ReadRules.exhaustive[Schema, AuthContext]()"),
      "empty skeleton schema should still use exhaustive read rules, not an implicit default"
    )

  test("skeleton wires AppWritePolicy into AppMain"):
    val text = skeleton("jvm/AppMain.scala")
    assert(
      text.contains("override val writePolicy: WriteRules[Schema, AuthContext] = AppWritePolicy"),
      "generated AppMain must expose AppWritePolicy so the writer row-gates every mutation"
    )

  test("skeleton Access.scala starts with an explicit exhaustive write policy"):
    val text = skeleton("shared/Access.scala")
    assert(
      text.contains("val AppWritePolicy: WriteRules[Schema, AppAccess.AuthContext]"),
      "generated apps must declare an AppWritePolicy next to the read policy"
    )
    assert(
      text.contains("WriteRules.exhaustive[Schema, AppAccess.AuthContext]()"),
      "empty skeleton schema should still use exhaustive write rules, not an unguarded default"
    )

  test("skeleton command docs require explicit command access"):
    val text = skeleton("shared/Commands.scala")
    assert(
      text.contains("Every app command must declare `access`"),
      "generated command specs must not leave authorization implicit"
    )
    assert(
      text.contains("def access = AccessRule.authenticated[Schema, CreateItemCommand]"),
      "skeleton examples should nudge ordinary app commands toward authenticated access"
    )
    assert(
      text.contains("server still runs"),
      "frontend command authorization docs must remain clearly UX-only"
    )
