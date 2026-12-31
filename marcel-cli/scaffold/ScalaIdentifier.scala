package marcel.cli.scaffold

import java.util.Locale
import marcel.cli.contract.model.*
import marcel.cli.inspection.inventory.AppContractSnapshot
import marcel.cli.naming.CaseName

/** Scala names the scaffolder generates, backticked when reserved. */
private[cli] object ScalaIdentifier:
  private val reservedWords: Set[String] = Set(
    "abstract",
    "case",
    "catch",
    "class",
    "def",
    "do",
    "else",
    "enum",
    "export",
    "extends",
    "false",
    "final",
    "finally",
    "for",
    "forSome",
    "given",
    "if",
    "implicit",
    "import",
    "lazy",
    "macro",
    "match",
    "new",
    "null",
    "object",
    "override",
    "package",
    "private",
    "protected",
    "return",
    "sealed",
    "super",
    "then",
    "this",
    "throw",
    "trait",
    "true",
    "try",
    "type",
    "val",
    "var",
    "while",
    "with",
    "yield"
  )

  // Only derived names reach here; contract refs are PascalCase by schema.
  def render(name: String): String = if isPlainIdentifier(name) then name else s"`$name`"

  private[cli] def isPlainIdentifier(name: String): Boolean =
    name.nonEmpty && !reservedWords(name) && name.head.isLetter &&
      name.forall(character => character.isLetterOrDigit || character == '_')

  def camel(kebabId: String): String =
    val parts = kebabId.split('-').toList.filter(_.nonEmpty)
    parts.headOption.map(_.toLowerCase(Locale.ROOT)).getOrElse("") +
      parts.drop(1).map(_.capitalize).mkString

  def lowercaseFirst(name: String): String =
    name.headOption.fold(name)(head => s"${head.toLower}${name.drop(1)}")

  /** The `Schema` collection an entity's rows are read through: the label the app gave it, or the
    * ref with an `s` for an entity its `Schema` does not hold yet.
    */
  def schemaLabel(entity: Entity, snapshot: AppContractSnapshot): String =
    snapshot.schemaLabels
      .find(_.entityRef == entity.ref)
      .fold(s"${lowercaseFirst(entity.ref)}s")(_.label)

  /** The `AppScope` case a role scope names; None when it is not kebab-case. */
  def scopeCase(scope: String): Option[String] =
    Option.when(isKebabIdentifier(scope))(CaseName.fromKebab(scope))

  private def isKebabIdentifier(value: String): Boolean =
    value.nonEmpty && value.head.isLower && value.zipWithIndex.forall { case (character, index) =>
      character.isLower || character.isDigit ||
      (character == '-' && index > 0 && index < value.length - 1 && value(index - 1) != '-')
    }
