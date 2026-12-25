package marcel.cli.scaffold

import cats.data.NonEmptyList
import java.nio.file.Files
import marcel.cli.contract.model.*
import marcel.cli.inspection.inventory.*
import marcel.cli.report.*
import marcel.cli.workspace.*

/** Shared rendering and TASTy-anchored source edits for scaffolding. */
private[cli] object ScaffoldSourceSupport:
  /** Inverse accessors need both entities in Schema. */
  def entityMethods(
      scaffoldContext: ScaffoldContext,
      entity: Entity,
      schemaEntityRefs: Set[String]
  ): List[ScaffoldContext.GeneratedMethod] =
    val forward = scaffoldContext.forwardAccessors(entity)
    val inverse =
      if !schemaEntityRefs(entity.ref) then Nil
      else
        scaffoldContext
          .backReferences(entity.ref)
          .filter(backReference => schemaEntityRefs(backReference.childRef))
          .map(backReference =>
            ScaffoldContext.GeneratedMethod(backReference.name, backReference.source)
          )
    (forward ++ inverse).distinctBy(_.name)

  /** Add missing inverse accessors without duplicating compiled methods. */
  def addBackReferencesToExistingTargets(
      workspace: WorkspaceLayout,
      scaffoldContext: ScaffoldContext,
      schemaEntityRefs: Set[String],
      generatedTargetRefs: Set[String]
  ): List[FileChange] =
    val edits = scaffoldContext.backReferencesByTarget.toList.flatMap {
      case (targetRef, references) =>
        val additions = references.filter(reference => schemaEntityRefs(reference.childRef))
        Option.when(
          additions.nonEmpty && schemaEntityRefs(targetRef) && !generatedTargetRefs(targetRef)
        )(targetRef -> additions)
    }
    edits.flatMap { case (targetRef, references) =>
      for
        target <- scaffoldContext.snapshot.entities.find(_.ref == targetRef).toList
        declaration <- scaffoldContext.declaration(targetRef).toList
        before <- workspace.read(target.source.file).toList
        existing = declaration.methods.toSet
        additions = references.filterNot(reference => existing(reference.name)).distinctBy(_.name)
        if additions.nonEmpty
        after = additions.foldLeft(before)((source, reference) =>
          ScaffoldSourceEditor.insertMember(source, declaration, reference.source)
        )
        if after != before
      yield
        workspace.write(target.source.file, after)
        FileChange(
          target.source.file,
          FileChangeKind.Scaffold,
          additions.map(reference => s"$targetRef.${reference.name}")
        )
    }

  def materializeSkeletonTestFiles(
      workspace: WorkspaceLayout,
      scaffoldContext: ScaffoldContext
  ): List[FileChange] =
    SkeletonTestSources.files
      .filter(_.requiredDeclarations.forall(scaffoldContext.isDeclared))
      .flatMap(file => writeIfAbsent(workspace, file.path, file.source))

  private def writeIfAbsent(
      workspace: WorkspaceLayout,
      relativePath: String,
      source: String
  ): Option[FileChange] =
    val path = workspace.resolve(relativePath)
    Option.when(!Files.exists(path)) {
      workspace.write(relativePath, source)
      FileChange(
        relativePath,
        FileChangeKind.Scaffold,
        List(path.getFileName.toString.stripSuffix(".scala"))
      )
    }

  /** Declares the contract's roles as `AppAccess.AppScope` cases and wires the registry. A new enum
    * is written with its `EnumCopy` declared and listed in the Copy catalog, or not at all; `Left`
    * says why. A stored enum also named `AppScope` is refused: both would own its catalog section.
    */
  def materializeRoles(
      workspace: WorkspaceLayout,
      scaffoldContext: ScaffoldContext
  ): Either[Diagnostic, List[FileChange]] =
    val cases = scaffoldContext.scopeCases
    val storedNamesake = scaffoldContext.contract.document.model.enums.zipWithIndex
      .find((stored, _) => stored.ref == ScopeEnumPath.last)
    if cases.isEmpty then Right(Nil)
    else
      storedNamesake match
        case Some((_, index)) => Left(scopeEnumNamesake(index))
        case None =>
          val enumChanges = scaffoldContext.appScopeDeclaration match
            case Some(declaration) =>
              Right(
                editDeclaration(workspace, declaration, ScopeEnum)((source, found) =>
                  ScaffoldSourceEditor.insertEnumCases(source, found, cases)
                ).toList
              )
            case None =>
              scaffoldContext.declaration(ScopeEnumPath.head) match
                case None => Right(Nil)
                case Some(declaration) => createScopeEnum(workspace, declaration, cases)
          enumChanges.map(changes =>
            val hasScopeEnum = scaffoldContext.appScopeDeclaration.nonEmpty || changes.nonEmpty
            changes ++ Option
              .when(hasScopeEnum)(scaffoldContext.appMainDeclaration)
              .flatten
              .filterNot(_.methods.contains("scopeRegistry"))
              .flatMap(declaration =>
                editDeclaration(workspace, declaration, "scopeRegistry")((source, found) =>
                  ScaffoldSourceEditor.insertMember(
                    source,
                    found,
                    "override def scopeRegistry: ScopeRegistry[?] = " +
                      s"summon[ScopeRegistry[$ScopeEnum]]"
                  )
                )
              )
          )

  private val ScopeEnumPath = NonEmptyList.of("AppAccess", "AppScope")
  private val ScopeEnum = ScopeEnumPath.toList.mkString(".")

  // AppAccess may live in Copy.scala: plan both edits on one source.
  private def createScopeEnum(
      workspace: WorkspaceLayout,
      appAccess: ActualDeclaration,
      cases: List[String]
  ): Either[Diagnostic, List[FileChange]] =
    val accessFile = appAccess.source.file
    val copyFile = ActiveSourceScaffolder.CoreFile.Copy.relativePath
    workspace.read(accessFile) match
      case None => Right(Nil)
      case Some(accessBefore) =>
        val accessAfter = ScaffoldSourceEditor.insertMember(
          accessBefore,
          appAccess,
          s"import app.Copy.given\n\nenum ${ScopeEnumPath.last} extends MarcelScope " +
            s"derives ScopeRegistry:\n  case ${cases.mkString(", ")}"
        )
        if accessAfter == accessBefore then Right(Nil)
        else
          for
            copyBefore <- (if copyFile == accessFile then Some(accessAfter)
                           else workspace.read(copyFile))
              .toRight(rolesNotMaterialized(copyFile, "it does not exist"))
            copyAfter <- SourceEdit
              .addCopyEnum(copyBefore, ScopeEnumPath)
              .left
              .map(failure => rolesNotMaterialized(copyFile, failure.toString))
          yield
            if copyFile == accessFile then
              workspace.write(copyFile, copyAfter)
              List(
                FileChange(
                  copyFile,
                  FileChangeKind.Scaffold,
                  List(ScopeEnum, s"EnumCopy[$ScopeEnum]")
                )
              )
            else
              workspace.write(accessFile, accessAfter)
              workspace.write(copyFile, copyAfter)
              List(
                FileChange(accessFile, FileChangeKind.Scaffold, List(ScopeEnum)),
                FileChange(copyFile, FileChangeKind.Scaffold, List(s"EnumCopy[$ScopeEnum]"))
              )

  private def rolesNotMaterialized(file: String, reason: String): Diagnostic =
    Diagnostic(
      DriftCode.ScaffoldEditUnsupported,
      file,
      s"marcel app scaffold could not edit $file: $reason. It added no $ScopeEnum enum for the " +
        "contract's roles, so it scaffolded nothing else",
      hint = Some(s"Fix $file and run marcel app scaffold again.")
    )

  private def scopeEnumNamesake(index: Int): Diagnostic =
    Diagnostic(
      DriftCode.ScaffoldEditUnsupported,
      s"model.enums[$index].ref",
      s"the stored enum ${ScopeEnumPath.last} would share the translation catalog's " +
        s"enums.${ScopeEnumPath.last} section with $ScopeEnum, which holds the contract's " +
        "roles, so marcel app scaffold scaffolded nothing",
      hint = Some(s"Rename the stored enum's ref and run marcel app scaffold again.")
    )

  private def editDeclaration(
      workspace: WorkspaceLayout,
      declaration: ActualDeclaration,
      changedDeclaration: String
  )(
      edit: (String, ActualDeclaration) => String
  ): Option[FileChange] =
    val relativePath = declaration.source.file
    workspace.read(relativePath).flatMap { before =>
      val after = edit(before, declaration)
      Option.when(after != before) {
        workspace.write(relativePath, after)
        FileChange(relativePath, FileChangeKind.Scaffold, List(changedDeclaration))
      }
    }
