package marcel.cli.contract.rules

import marcel.cli.contract.model.*
import marcel.cli.report.*

private[cli] object UseCaseValidation:
  import ContractCode.*

  // \b keeps English stems out of Portuguese words; daily, overdue: whole words.
  private val TemporalToken =
    ("(?iu).*(agendar|lembrete|prazo|expira|diário|cron|futuro|" +
      "\\bschedul|\\bremind|\\bdeadline|\\bexpir|\\bdaily\\b|\\boverdue\\b|\\bdelay).*").r

  def diagnostics(references: ContractReferences): List[Diagnostic] =
    val document = references.document
    val caseDiagnostics = document.domains.zipWithIndex.flatMap((domain, domainIndex) =>
      domain.cases.zipWithIndex.flatMap((useCase, index) =>
        useCaseDiagnostics(useCase, s"domains[$domainIndex].cases[$index]", references)
      )
    )
    effectTitleDiagnostics(document) ++ caseDiagnostics ++ queriesWithoutPage(document)

  /** A case's description finding follows the findings of its subcases. */
  private def useCaseDiagnostics(
      useCase: UseCase,
      path: String,
      references: ContractReferences
  ): List[Diagnostic] =
    val titleFinding =
      BlankProse.diagnostic(useCase.title, TitleRequired, s"$path.title", "title")
    val descriptionFinding = Option.when(useCase.description.isEmpty)(
      Diagnostic(UseCaseDescriptionRecommended, s"$path.description", "description is recommended")
    )
    titleFinding.toList ++ operationDiagnostics(useCase, path, references) ++
      subcaseDiagnostics(useCase, path, references) ++ descriptionFinding.toList

  private def operationDiagnostics(
      useCase: UseCase,
      path: String,
      references: ContractReferences
  ): List[Diagnostic] =
    useCase match
      case command: UseCase.Command =>
        signatureDiagnostics(command, path, references) ++
          scheduleDiagnostic(command, path).toList ++
          commandEffectDiagnostics(command, path, references) ++
          PatchValidation.diagnostics(command, path, references)
      case query: UseCase.Query =>
        signatureDiagnostics(query, path, references) ++
          FilePlacementValidation.result(query, path)
      case _: UseCase.Navigation => Nil

  private def signatureDiagnostics(
      operation: UseCase.Operation,
      path: String,
      references: ContractReferences
  ): List[Diagnostic] =
    argumentDiagnostics(operation, path, references) ++
      ownerArgumentDiagnostic(operation, path, references).toList

  private def subcaseDiagnostics(
      useCase: UseCase,
      path: String,
      references: ContractReferences
  ): List[Diagnostic] =
    useCase.subcases.zipWithIndex.flatMap { (subcase, index) =>
      val subcasePath = s"$path.subcases[$index]"
      val nestedSubcaseFinding = Option.when(subcase.subcases.nonEmpty)(
        Diagnostic(SubcaseDepthExceeded, s"$subcasePath.subcases", "subcases cannot nest")
      )
      nestedSubcaseFinding.toList ++ useCaseDiagnostics(subcase, subcasePath, references)
    }

  private def argumentDiagnostics(
      operation: UseCase.Operation,
      path: String,
      references: ContractReferences
  ): List[Diagnostic] =
    val positionedArguments = operation.args.zipWithIndex
    val duplicateFindings =
      Repeats
        .of(positionedArguments)((field, _) => field.name)
        .map((field, index) =>
          Diagnostic(
            DuplicateArgument,
            s"$path.args[$index].name",
            s"duplicate argument '${field.name}'"
          )
        )
    duplicateFindings ++ positionedArguments.flatMap {
      case (field: Field, index) =>
        FieldValidation.diagnostics(field, s"$path.args[$index]", references) ++
          FilePlacementValidation.argument(operation, field, s"$path.args[$index]")
      case (patch: PatchArgument, index) =>
        BlankProse
          .diagnostic(patch.label, LabelRequired, s"$path.args[$index].label", "label")
          .toList ++
          FilePlacementValidation.patch(patch.patch, s"$path.args[$index].type", references)
    }

  private def ownerArgumentDiagnostic(
      operation: UseCase.Operation,
      path: String,
      references: ContractReferences
  ): Option[Diagnostic] =
    references.ownerArgument(operation).flatMap { case ResolvedOwnerArgument(owner, argument) =>
      argument match
        case Field(_, _, ValueShape.Reference(actualEntity), _, _, _, _, _)
            if actualEntity == owner.entity =>
          None
        case patch: PatchArgument if patch.patch.entity == owner.entity => None
        case _ =>
          Some(
            Diagnostic(
              OwnerArgumentTypeMismatch,
              s"$path.access.argument",
              s"owner argument '${argument.name}' must reference or patch entity '${owner.entity}'"
            )
          )
    }

  private def scheduleDiagnostic(command: UseCase.Command, path: String): Option[Diagnostic] =
    val mechanismText =
      (List(command.title, command.description.getOrElse("")) ++ command.args.map(_.label))
        .mkString(" ")
    Option.when(TemporalToken.matches(mechanismText) && command.schedule.isEmpty)(
      Diagnostic(
        ScheduleRequired,
        s"$path.schedule",
        "command contains temporal language and must choose delayed, cron, temporal-rule, or none",
        Some("Read scheduling and choose the actual mechanism explicitly.")
      )
    )

  private def commandEffectDiagnostics(
      command: UseCase.Command,
      path: String,
      references: ContractReferences
  ): List[Diagnostic] =
    command.effects.toList.zipWithIndex.flatMap((effect, index) =>
      effectDiagnostics(effect, s"$path.effects[$index]", references)
    )

  private def effectTitleDiagnostics(document: ContractDocument): List[Diagnostic] =
    val requests = document.commands.flatMap(_.effects.toList).collect {
      case effect: Effect.RequestEffect => effect
    }
    requests.groupBy(_.ref).toList.sortBy(_._1).collect {
      case (ref, effects) if effects.flatMap(_.title).distinct.sizeIs > 1 =>
        Diagnostic(
          DuplicateEffectTitle,
          "domains",
          s"request-effect '$ref' has conflicting titles across the contract"
        )
    }

  private def effectDiagnostics(
      effect: Effect,
      path: String,
      references: ContractReferences
  ): List[Diagnostic] =
    val cardinalityFinding = Option.when(effect.cardinality.max.exists(_ < effect.cardinality.min))(
      Diagnostic(
        InvalidCardinality,
        s"$path.cardinality",
        "effect cardinality max cannot be below min"
      )
    )
    val targetFindings = effect match
      case update: Effect.Update
          if references.entity(update).recordKind != RecordKind.CurrentState =>
        List(
          Diagnostic(
            RecordUpdateForbidden,
            s"$path.entity",
            "update effects may only target current-state entities"
          )
        )
      case delete: Effect.Delete => deleteDiagnostics(references.entity(delete), path)
      case transition: Effect.Transition =>
        Option
          .when(references.entity(transition).recordKind != RecordKind.LifecycleRecord)(
            Diagnostic(
              TransitionRequiresLifecycleRecord,
              s"$path.entity",
              "transition effects require a lifecycle-record entity"
            )
          )
          .toList
      case _ => Nil
    cardinalityFinding.toList ++ targetFindings

  private def deleteDiagnostics(entity: Entity, path: String): List[Diagnostic] =
    val isDurable = entity.durability == Durability.Durable
    List(
      Option.when(entity.recordKind == RecordKind.ImmutableRecord && isDurable)(
        Diagnostic(
          DurableRecordDeleteForbidden,
          s"$path.entity",
          "delete effects cannot target durable immutable records"
        )
      ),
      Option.when(
        entity.recordKind == RecordKind.LifecycleRecord && isDurable &&
          entity.lifecycle.flatMap(_.deletableFrom).isEmpty
      )(
        Diagnostic(
          LifecycleDeleteStateRequired,
          s"$path.entity",
          "delete effects on durable lifecycle records require explicit deletableFrom states"
        )
      )
    ).flatten

  private def queriesWithoutPage(document: ContractDocument): List[Diagnostic] =
    val usedQueryIds = document.navigations.flatMap(_.uses).toSet
    document.operations
      .collect { case query: UseCase.Query if !usedQueryIds(query.id) => query }
      .map {
        case externalQuery: UseCase.ExternalQuery =>
          Diagnostic(
            QueryWithoutPageEdge,
            document.useCasePath(externalQuery),
            s"external-query '${externalQuery.id}' is consumed by no navigation case's 'uses' — declare the " +
              "page edge (so marcel app verify checks the page dispatches it) or confirm the " +
              "external query is deliberately page-less"
          )
        case liveQuery: UseCase.LiveQuery =>
          Diagnostic(
            LiveQueryWithoutPageEdge,
            document.useCasePath(liveQuery),
            s"live-query '${liveQuery.id}' is consumed by no navigation case's 'uses' — only a " +
              "page reads a live query",
            hint =
              Some("Name it in the 'uses' of each navigation case whose page shows its result.")
          )
      }
