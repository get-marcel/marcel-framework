package marcel.cli.env

import java.nio.file.{Files, Path}

/** Centralized CLI environment access and fallback paths. */
object CliEnv:

  type Read = String => Option[String]

  val fromProcess: Read = key => sys.env.get(key)

  /** Treat blank values as absent. */
  def value(key: String, read: Read = fromProcess): Option[String] =
    read(key).map(_.trim).filter(_.nonEmpty)

  /** Missing keys disable translation and let sync continue with a warning. */
  def anthropicApiKey(read: Read = fromProcess): Option[String] = value("ANTHROPIC_API_KEY", read)

  def i18nModel(read: Read = fromProcess): Option[String] = value("MARCEL_I18N_MODEL", read)

  def i18nBaseUrl(read: Read = fromProcess): Option[String] = value("MARCEL_I18N_BASE_URL", read)

  private val ContractSchemaName = "app-contract.schema.json"
  private val LegacyContractSchemaName = "use-cases.schema.json"
  private val TranslationSchemaName = "app-contract-translation.schema.json"
  private val LegacyTranslationSchemaName = "use-cases-translation.schema.json"
  private val StructuredRequirementsSchemaName = "structured-requirements.schema.json"

  /** Resolve from env override, framework root, then contract sibling. */
  def contractSchemaPath(contractPath: Path, read: Read = fromProcess): Path =
    value("MARCEL_CONTRACT_SCHEMA", read)
      .map(Path.of(_))
      .orElse(
        frameworkRoots(read)
          .map(root =>
            preferredSchema(
              root.resolve("framework/contract"),
              ContractSchemaName,
              LegacyContractSchemaName
            )
          )
          .headOption
      )
      .getOrElse(
        preferredSchema(contractPath.getParent, ContractSchemaName, LegacyContractSchemaName)
      )
      .toAbsolutePath
      .normalize

  /** Translation schema is optional when no candidate exists on disk. */
  def translationSchemaPath(contractPath: Path, read: Read = fromProcess): Option[Path] =
    value("MARCEL_CONTRACT_TRANSLATION_SCHEMA", read)
      .map(Path.of(_))
      .orElse(
        value("MARCEL_CONTRACT_SCHEMA", read)
          .map(Path.of(_).toAbsolutePath.normalize.getParent)
          .map(preferredSchema(_, TranslationSchemaName, LegacyTranslationSchemaName))
      )
      .orElse(
        frameworkRoots(read)
          .map(root =>
            preferredSchema(
              root.resolve("framework/contract"),
              TranslationSchemaName,
              LegacyTranslationSchemaName
            )
          )
          .find(Files.isRegularFile(_))
      )
      .orElse(
        Some(
          preferredSchema(
            contractPath.getParent,
            TranslationSchemaName,
            LegacyTranslationSchemaName
          )
        )
      )
      .map(_.toAbsolutePath.normalize)
      .filter(Files.isRegularFile(_))

  /** Structured requirements schema is optional when no candidate exists. */
  def structuredRequirementsSchemaPath(
      contractPath: Path,
      read: Read = fromProcess
  ): Option[Path] =
    value("MARCEL_STRUCTURED_REQUIREMENTS_SCHEMA", read)
      .map(Path.of(_))
      .orElse(
        value("MARCEL_CONTRACT_SCHEMA", read)
          .map(Path.of(_).toAbsolutePath.normalize.resolveSibling(StructuredRequirementsSchemaName))
      )
      .orElse(
        frameworkRoots(read)
          .map(_.resolve(s"framework/contract/$StructuredRequirementsSchemaName"))
          .find(Files.isRegularFile(_))
      )
      .orElse(Some(contractPath.resolveSibling(StructuredRequirementsSchemaName)))
      .map(_.toAbsolutePath.normalize)
      .filter(Files.isRegularFile(_))

  /** Framework root overrides are checked in precedence order. */
  private def frameworkRoots(read: Read): List[Path] =
    List("MARCEL_FRAMEWORK_ROOT", "FRAMEWORK_ROOT").flatMap(value(_, read)).map(Path.of(_))

  /** Fall back only when the canonical file is absent and the legacy file exists. */
  private def preferredSchema(directory: Path, canonicalName: String, legacyName: String): Path =
    val canonical = directory.resolve(canonicalName)
    val legacy = directory.resolve(legacyName)
    if Files.notExists(canonical) && Files.isRegularFile(legacy) then legacy else canonical

  /** The folder that holds the `marcel` command, which sets it. */
  def sdkRoot(read: Read = fromProcess): Option[Path] =
    value("MARCEL_SDK_ROOT", read).map(Path.of(_))

  def cloudUrl(read: Read = fromProcess): Option[String] = value("MARCEL_CLOUD_URL", read)

  val CloudTokenVariable = "MARCEL_TOKEN"

  def cloudToken(read: Read = fromProcess): Option[String] = value(CloudTokenVariable, read)

  /** This machine's Marcel folder, for what does not belong to one app. */
  def marcelHome(read: Read = fromProcess): Path =
    value("MARCEL_HOME", read).fold(Path.of(System.getProperty("user.home"), ".marcel"))(Path.of(_))

  def names(): Set[String] = sys.env.keySet.toSet

  /** Bloop heap is shared per machine. */
  def bloopHeap(read: Read = fromProcess): String = value("MARCEL_BLOOP_HEAP", read).getOrElse("4g")
