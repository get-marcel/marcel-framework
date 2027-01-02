package marcel.cli.scaffold

import cats.data.NonEmptyList
import marcel.cli.contract.model.*

private[cli] object ScaffoldRendering:

  /** Fields an entity declaration spells after `id`: framework timestamps, then the contract's. */
  def declaredFields(entity: Entity): List[Field] = TimestampFields ++ entity.fields

  private val TimestampFields: List[Field] = List(
    Field("createdAt", "Created at", ValueShape.DateTime),
    Field("updatedAt", "Updated at", ValueShape.DateTime)
  )

  def enumDeclaration(value: ContractEnum): String =
    s"""enum ${value.ref} derives EnumCodec:
  case ${value.values.toList.map(_.ref).mkString(", ")}"""

  def entityDeclarations(
      entity: Entity,
      companion: String,
      managedComment: Option[String],
      scaffoldContext: ScaffoldContext,
      schemaEntityRefs: Set[String]
  ): String =
    val storedFields =
      s"    id: RefTo[${entity.ref}]" ::
        argumentLines(declaredFields(entity), entity.ref, scaffoldContext)
    val annotations = List(
      Option.when(entity.boundedness == Boundedness.Unbounded)("@unbounded"),
      entity.ownership.map(owner => s"@ownedBy(${stringLiteral(owner.ownerField)})")
    ).flatten ++ entity.unique.map { unique =>
      val annotation = if unique.normalized then "uniqueKeysNormalized" else "uniqueKeys"
      s"@$annotation(${unique.fields.toList.map(stringLiteral).mkString(", ")})"
    }
    val accessors = ScaffoldSourceSupport.entityMethods(scaffoldContext, entity, schemaEntityRefs)
    val body =
      if accessors.isEmpty then ""
      else ":\n" + accessors.map(method => "  " + method.source).mkString("\n")
    val header = (annotations ++ managedComment.toList).map(_ + "\n").mkString
    s"""${header}case class ${entity.ref}(
${storedFields.mkString(",\n")}
) extends Entity[${entity.ref}] derives MarcelCodec, MarcelEntity$body

$companion

case class New${entity.ref}(
${argumentLines(entity.callerSuppliedFields, entity.ref, scaffoldContext).mkString(",\n")}
) derives MarcelCodec"""

  def patchShapeDeclaration(
      patch: PatchOf,
      entity: Entity,
      scaffoldContext: ScaffoldContext
  ): String =
    val fields = patch.fields.toList
      .flatMap(name => entity.fields.find(_.name == name))
      .map(field => s"    ${scaffoldContext.renderDeclaredFieldDeclaration(entity, field)}")
    s"""case class ${patch.shape}(
${fields.mkString(",\n")}
) extends PatchShape[${entity.ref}] derives PatchSchema"""

  def plainCompanion(entityRef: String): String =
    s"object $entityRef extends MarcelEntityCompanion[$entityRef]"

  def argumentLines(
      arguments: List[Argument],
      ownerRef: String,
      scaffoldContext: ScaffoldContext
  ): List[String] =
    arguments.map {
      case field: Field => s"    ${scaffoldContext.renderFieldDeclaration(field, ownerRef)}"
      case patch: PatchArgument =>
        s"    ${ScalaIdentifier.render(patch.name)}: ${SemanticTypes.source(patch.patch)}"
    }

  /** A multi-line `optimisticHint` body starts on its own line. */
  def commandSpec(
      commandRef: String,
      arguments: List[Argument],
      access: Access,
      accessExpression: String,
      validation: String,
      optimisticHint: String,
      canOverwriteNewerData: Boolean,
      scaffoldContext: ScaffoldContext
  ): String =
    val hintBody =
      if optimisticHint.contains('\n') then s"\n    $optimisticHint" else s" $optimisticHint"
    val conflictDecision =
      if canOverwriteNewerData then
        s"\n  override def whenDataChangedSinceSeen(conflict: Conflict[$commandRef]): " +
          "ConflictDecision = ???"
      else ""
    s"""case class $commandRef(
${argumentLines(arguments, commandRef, scaffoldContext).mkString(",\n")}
) derives MarcelCodec

object $commandRef extends ${commandAlias(access)}[$commandRef]:
  def access = $accessExpression$conflictDecision
  def validate(args: $commandRef, db: Db, clock: Clock): List[OperationError] = $validation
  def optimisticHint(args: $commandRef, db: Db): List[EventDraft] =$hintBody"""

  def commandAlias(access: Access): String =
    if access == Access.Public then "Public" else "Authed"

  def queryAlias(access: Access): String =
    if access == Access.Public then "PublicQuery" else "AuthedQuery"

  /** The proof an operation's access rule hands its handler. */
  def proofType(access: Access): String = if access == Access.Public then "Unit" else "User"

  // Older apps lack the live-query aliases, so name the framework type.
  def liveQuerySpec(access: Access, argumentsRef: String, resultType: String): String =
    s"LiveQuerySpec[Schema, AuthContext, $argumentsRef, " +
      s"${proofType(access)}, $resultType]"

  /** `???` stands in for access only the coder can write. */
  def accessExpression(
      access: Access,
      targetRef: String,
      scopes: Access.Scoped => NonEmptyList[String]
  ): String =
    access match
      case Access.Public => s"AccessRule.public[Schema, $targetRef]"
      case Access.Authenticated => s"AccessRule.authenticated[Schema, $targetRef]"
      case scoped: Access.Scoped =>
        scopedAccess("Schema", targetRef, scopes(scoped), scoped.mode).getOrElse("???")
      case _: Access.Owner | _: Access.Custom => "???"

  /** None when a scope names no `AppScope` case. */
  def scopedAccess(
      schemaType: String,
      targetRef: String,
      scopes: NonEmptyList[String],
      mode: ScopeMode
  ): Option[String] =
    scopes.traverse(ScalaIdentifier.scopeCase).map { scopeCases =>
      val cases = scopeCases.map(scope => s"AppAccess.AppScope.$scope")
      val caseList = cases.toList.mkString(", ")
      mode match
        case ScopeMode.Any =>
          s"AccessRule.requireAnyScope[$schemaType, $targetRef]($caseList)"
        case ScopeMode.All if cases.length == 1 =>
          s"AccessRule.requireScope[$schemaType, $targetRef](${cases.head})"
        case ScopeMode.All =>
          s"AccessRule.requireAllScopes[$schemaType, $targetRef]($caseList)"
    }

  def appendBlocks(source: String, blocks: List[String]): String =
    source.stripTrailing + "\n\n" + blocks.mkString("\n\n") + "\n"

  def stringLiteral(value: String): String =
    val escaped = value.flatMap {
      case '\\' => "\\\\"
      case '"' => "\\\""
      case '\n' => "\\n"
      case '\r' => "\\r"
      case '\t' => "\\t"
      case character => character.toString
    }
    s"\"$escaped\""
