package marcel.cli.i18n

import marcel.cli.contract.model.*

/** The contract text a translation covers, keyed, in contract order. */
object TranslatableContractText:

  def entries(contract: Contract): List[ContractEntry] =
    val document = contract.document
    document.header.toList.flatMap(header =>
      texts(
        ContractKey.of("app") -> header.title.value,
        ContractKey.of("description") -> header.description.value
      )
    ) ++
      document.model.entities.flatMap(entityEntries) ++
      document.model.enums.flatMap(enumEntries) ++
      document.model.roles.flatMap { role =>
        val path = ContractKey.of("roles", role.id)
        texts(path / "title" -> role.title, path / "description" -> role.description)
      } ++
      document.allCases.flatMap(useCaseEntries) ++
      document.allRules.flatMap { rule =>
        val path = ContractKey.of("rules", rule.id)
        texts(path / "title" -> rule.title) ++ optionalText(path / "description", rule.description)
      } ++
      document.temporalRules.flatMap(temporalRuleEntries) ++
      document.domains.flatMap(domainEntries)

  private def text(path: ContractKey, value: String): Option[ContractEntry] =
    Option.when(!NonBlankText.isBlank(value))(ContractEntry(path, value))

  private def texts(pairs: (ContractKey, String)*): List[ContractEntry] =
    pairs.toList.flatMap(text.tupled)

  private def optionalText(path: ContractKey, value: Option[String]): List[ContractEntry] =
    value.flatMap(text(path, _)).toList

  private def fieldEntries(base: ContractKey, argument: Argument): List[ContractEntry] =
    val path = base / argument.name
    val shape = argument match
      case field: Field => shapeEntries(path / "type", field.`type`)
      case _: PatchArgument => Nil
    texts(path / "label" -> argument.label) ++
      optionalText(path / "description", argument.description) ++ shape

  private def shapeEntries(base: ContractKey, shape: ValueShape): List[ContractEntry] =
    shape match
      case ValueShape.JsonValue(description) => optionalText(base / "description", description)
      case ValueShape.ListOf(items, _, _) => shapeEntries(base / "items", items)
      case ValueShape.ObjectOf(fields) => fields.flatMap(fieldEntries(base / "fields", _))
      case _ => Nil

  private def entityEntries(entity: Entity): List[ContractEntry] =
    val path = ContractKey.of("entities", entity.id)
    texts(path / "title" -> entity.title, path / "description" -> entity.description) ++
      entity.fields.flatMap(fieldEntries(path / "fields", _)) ++
      entity.lifecycle.toList.flatMap(_.transitions).flatMap { transition =>
        optionalText(path / "transitions" / transition.id / "title", transition.title.map(_.value))
      }

  private def enumEntries(contractEnum: ContractEnum): List[ContractEntry] =
    val path = ContractKey.of("enums", contractEnum.id)
    texts(path / "title" -> contractEnum.title, path / "description" -> contractEnum.description) ++
      contractEnum.values.toList.flatMap { value =>
        val valuePath = path / "values" / value.id
        texts(valuePath / "title" -> value.title, valuePath / "description" -> value.description)
      }

  private def useCaseEntries(useCase: UseCase): List[ContractEntry] =
    val path = ContractKey.of("useCases", useCase.id)
    val shapes = useCase match
      case query: UseCase.Query =>
        query.args.flatMap(fieldEntries(path / "args", _)) ++
          shapeEntries(path / "result", query.result)
      case command: UseCase.Command =>
        command.args.flatMap(fieldEntries(path / "args", _)) ++
          command.effects.toList.flatMap {
            case effect: Effect.RequestEffect =>
              optionalText(path / "effects" / effect.ref / "title", effect.title.map(_.value))
            case _ => Nil
          }.distinct
      case _: UseCase.Navigation => Nil
    texts(path / "title" -> useCase.title) ++
      optionalText(path / "description", useCase.description) ++
      optionalText(path / "precondition", useCase.precondition) ++
      optionalText(path / "postcondition", useCase.postcondition) ++
      shapes

  private def temporalRuleEntries(rule: ContractTemporalRule): List[ContractEntry] =
    val path = ContractKey.of("temporalRules", rule.id)
    def emissionEntries(base: ContractKey, emits: List[TemporalEmission]): List[ContractEntry] =
      emits.flatMap(emission =>
        optionalText(base / "emissions" / emission.ref / "description", emission.description)
      )
    val actionEntries = rule.action match
      case TemporalAction.Emit(emits) => emissionEntries(path, emits.toList)
      case TemporalAction.Escalate(steps) =>
        steps.toList.flatMap { step =>
          val stepPath = path / "steps" / step.key
          texts(stepPath / "title" -> step.title) ++
            optionalText(stepPath / "description", step.description) ++
            emissionEntries(stepPath, step.emits.toList)
        }
    texts(path / "title" -> rule.title, path / "description" -> rule.description) ++ actionEntries

  private def domainEntries(domain: Domain): List[ContractEntry] =
    val path = ContractKey.of("domains", domain.id)
    optionalText(path / "title", domain.title) ++
      optionalText(path / "description", domain.description) ++
      domain.diagrams.flatMap { diagram =>
        val diagramPath = ContractKey.of("diagrams", diagram.id)
        texts(diagramPath / "title" -> diagram.title) ++
          optionalText(diagramPath / "description", diagram.description) ++
          List(
            // Diagram translation replaces the full Mermaid source.
            ContractEntry(diagramPath / "mermaid", diagram.mermaid, isRequired = false)
          )
      }
