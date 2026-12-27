package marcel.cli.env

import munit.FunSuite

import java.nio.file.{Files, Path}

/** Covers environment parsing and schema-path precedence. */
class CliEnvSpec extends FunSuite:

  private def env(pairs: (String, String)*): CliEnv.Read = pairs.toMap.get

  test("a variable set to whitespace reads as absent") {
    assertEquals(CliEnv.value("KEY", env("KEY" -> "   ")), None)
    assertEquals(CliEnv.value("KEY", env("KEY" -> " value ")), Some("value"))
    assertEquals(CliEnv.value("KEY", env()), None)
  }

  test("the i18n variables are read here and nowhere else") {
    val configured = env(
      "ANTHROPIC_API_KEY" -> "secret",
      "MARCEL_I18N_MODEL" -> "claude-haiku-4-5",
      "MARCEL_I18N_BASE_URL" -> "http://localhost:9999"
    )
    assertEquals(CliEnv.anthropicApiKey(configured), Some("secret"))
    assertEquals(CliEnv.i18nModel(configured), Some("claude-haiku-4-5"))
    assertEquals(CliEnv.i18nBaseUrl(configured), Some("http://localhost:9999"))
    assertEquals(CliEnv.anthropicApiKey(env()), None)
  }

  test("MARCEL_CONTRACT_SCHEMA wins, then a framework root, then the contract's own sibling") {
    val contract = Path.of("/apps/demo/.studio/app-contract.json")
    assertEquals(
      CliEnv.contractSchemaPath(contract, env("MARCEL_CONTRACT_SCHEMA" -> "/schemas/v8.json")),
      Path.of("/schemas/v8.json")
    )
    assertEquals(
      CliEnv.contractSchemaPath(contract, env("MARCEL_FRAMEWORK_ROOT" -> "/marcel")),
      Path.of("/marcel/framework/contract/app-contract.schema.json")
    )
    assertEquals(
      CliEnv.contractSchemaPath(contract, env()),
      Path.of("/apps/demo/.studio/app-contract.schema.json")
    )
  }

  /** A missing translation schema disables translation validation. */
  test("the translation schema is only returned when the file really exists") {
    val studio = Files.createTempDirectory("marcel-cli-env")
    val contract = studio.resolve("app-contract.json")
    assertEquals(CliEnv.translationSchemaPath(contract, env()), None)

    val sibling = studio.resolve("app-contract-translation.schema.json")
    Files.writeString(sibling, "{}")
    assertEquals(CliEnv.translationSchemaPath(contract, env()), Some(sibling))
    assertEquals(
      CliEnv.translationSchemaPath(contract, env("MARCEL_CONTRACT_TRANSLATION_SCHEMA" -> "/nope")),
      None
    )
    assertEquals(
      CliEnv.translationSchemaPath(
        contract,
        env("MARCEL_CONTRACT_TRANSLATION_SCHEMA" -> sibling.toString)
      ),
      Some(sibling)
    )
  }

  test("schema lookup falls back to legacy names only while canonical files are absent") {
    val studio = Files.createTempDirectory("marcel-cli-schema-fallback")
    val contract = studio.resolve("app-contract.json")
    val legacyContractSchema = studio.resolve("use-cases.schema.json")
    val legacyTranslationSchema = studio.resolve("use-cases-translation.schema.json")
    Files.writeString(legacyContractSchema, "{}")
    Files.writeString(legacyTranslationSchema, "{}")

    assertEquals(CliEnv.contractSchemaPath(contract, env()), legacyContractSchema)
    assertEquals(CliEnv.translationSchemaPath(contract, env()), Some(legacyTranslationSchema))

    val canonicalContractSchema = studio.resolve("app-contract.schema.json")
    val canonicalTranslationSchema = studio.resolve("app-contract-translation.schema.json")
    Files.writeString(canonicalContractSchema, "not a schema")
    Files.writeString(canonicalTranslationSchema, "not a schema")

    assertEquals(CliEnv.contractSchemaPath(contract, env()), canonicalContractSchema)
    assertEquals(CliEnv.translationSchemaPath(contract, env()), Some(canonicalTranslationSchema))
  }

  /** Requirements schema resolves beside the selected contract schema. */
  test("the structured-requirements schema follows the contract schema, and only when it exists") {
    val framework = Files.createTempDirectory("marcel-cli-env-requirements")
    val contract = framework.resolve("app-contract.json")
    assertEquals(CliEnv.structuredRequirementsSchemaPath(contract, env()), None)

    val sibling = framework.resolve("structured-requirements.schema.json")
    Files.writeString(sibling, "{}")
    assertEquals(CliEnv.structuredRequirementsSchemaPath(contract, env()), Some(sibling))

    val contractSchema = framework.resolve("app-contract.schema.json")
    Files.writeString(contractSchema, "{}")
    val elsewhere = Files.createTempDirectory("marcel-cli-env-elsewhere").resolve("app.json")
    assertEquals(
      CliEnv.structuredRequirementsSchemaPath(
        elsewhere,
        env("MARCEL_CONTRACT_SCHEMA" -> contractSchema.toString)
      ),
      Some(sibling)
    )
    assertEquals(
      CliEnv.structuredRequirementsSchemaPath(
        contract,
        env("MARCEL_STRUCTURED_REQUIREMENTS_SCHEMA" -> "/nope")
      ),
      None
    )
  }

  test("the bloop heap falls back to the same default every build script uses") {
    assertEquals(CliEnv.bloopHeap(env()), "4g")
    assertEquals(CliEnv.bloopHeap(env("MARCEL_BLOOP_HEAP" -> "10g")), "10g")
  }

  test("the SDK root is known only when the marcel command sets it") {
    assertEquals(CliEnv.sdkRoot(env("MARCEL_SDK_ROOT" -> "/sdk")), Some(Path.of("/sdk")))
    assertEquals(CliEnv.sdkRoot(env()), None)
  }
