package marcel.cli.scaffold

import cats.data.NonEmptyList
import marcel.cli.contract.model.*
import marcel.cli.report.*
import marcel.cli.workspace.*

import java.nio.charset.StandardCharsets
import java.nio.file.Files
import scala.util.matching.Regex

import ContractReferences.EntityNamingNode

object ManagedComments:
  def refresh(workspace: WorkspaceLayout, contract: Contract): List[FileChange] =
    rewrites(workspace, contract, acceptLegacyHeader = false).map { (rendered, change) =>
      workspace.write(change.path, rendered)
      change
    }

  def staleDiagnostics(workspace: WorkspaceLayout, contract: Contract): List[Diagnostic] =
    rewrites(workspace, contract, acceptLegacyHeader = true).map { (_, change) =>
      Diagnostic(
        DriftCode.ManagedCommentsOutOfSync,
        change.path,
        "managed AppContract comments are stale",
        hint = Some("Run marcel app scaffold to refresh JSON-owned comments.")
      )
    }

  private def rewrites(
      workspace: WorkspaceLayout,
      contract: Contract,
      acceptLegacyHeader: Boolean
  ): List[(String, FileChange)] =
    val descriptions = contract.document.model.entities.map(e => e.ref -> entityBlock(e)).toMap ++
      contract.document.model.enums.map(e => e.ref -> enumBlock(e)).toMap ++
      contract.document.allCases.map(c => c.ref -> useCaseBlock(c, contract)).toMap ++
      contract.document.temporalRules
        .map(rule => temporalDeclarationRef(rule) -> temporalRuleBlock(rule))
        .toMap
    SourceRoot.application.flatMap(workspace.scalaSources).flatMap { path =>
      val before = Files.readString(path, StandardCharsets.UTF_8)
      val withoutObsolete = removeObsoleteBlocks(before, descriptions.keySet)
      val after =
        descriptions.toList.sortBy(_._1).foldLeft(withoutObsolete) { case (source, (ref, block)) =>
          replaceForDeclaration(source, ref, block)
        }
      val isFresh =
        after == before || (acceptLegacyHeader && after == canonicalizeLegacyHeaders(before))
      Option.unless(isFresh)(
        (
          after,
          FileChange(
            workspace.relativePath(path),
            FileChangeKind.ManagedComments,
            descriptions.keys.toList.sorted
          )
        )
      )
    }

  /** First insertion and refresh render entity blocks through this function. */
  def entityBlock(entity: Entity): String =
    block(entity.ref, List(s"Entity: ${entity.title}", s"Definition: ${entity.description}"))

  def enumBlock(contractEnum: ContractEnum): String =
    block(
      contractEnum.ref,
      List(
        s"Enumeration: ${contractEnum.title}",
        s"Definition: ${contractEnum.description}",
        s"States/values: ${contractEnum.values.toList.map(_.title).mkString(", ")}"
      )
    )

  /** Needs contract data for titles, rules, and temporal rules. */
  def useCaseBlock(useCase: UseCase, contract: Contract): String =
    val temporalRules = contract.attachedTemporalRules(useCase)
    val (schedule, effects) = useCase match
      case command: UseCase.Command => (command.schedule, command.effects.toList)
      case _: UseCase.Query | _: UseCase.Navigation => (None, Nil)
    val lines = List(
      s"Use case: ${useCase.title}",
      useCase.description.map(v => s"Intent: $v").getOrElse(""),
      useCase.precondition.map(v => s"Precondition: $v").getOrElse(""),
      useCase.postcondition.map(v => s"Result: $v").getOrElse(""),
      schedule.map(v => s"Schedule: ${scheduleText(v)}").getOrElse(""),
      if temporalRules.nonEmpty then
        s"Temporal rules: ${temporalRules.map(value => s"${value.title} — ${value.description}").mkString("; ")}"
      else "",
      if temporalRules.nonEmpty then
        s"Temporal structure: ${temporalRules.map(temporalStructure).mkString("; ")}"
      else "",
      if temporalRules.flatMap(temporalConditions).nonEmpty then
        s"Temporal conditions (context, not compared): ${temporalRules.flatMap(temporalConditions).mkString("; ")}"
      else "",
      if temporalRules.nonEmpty then
        s"Temporal events (context, not compared): ${temporalRules.flatMap(temporalEmissions(_).toList).mkString(", ")}"
      else "",
      if effects.nonEmpty then s"Effects: ${effects.map(effectText(_, contract)).mkString(", ")}"
      else "",
      if useCase.rules.nonEmpty then
        s"Rules: ${contract
            .ownRules(useCase)
            .map(rule => rule.description.fold(rule.title)(text => s"${rule.title} — $text"))
            .mkString("; ")}"
      else ""
    ).filter(_.nonEmpty)
    block(useCase.ref, lines ++ pageLines(useCase, contract))

  private def canonicalizeLegacyHeaders(source: String): String =
    source.replace(
      s"// Generated from ${WorkspaceLayout.LegacyAppContractFile}; local edits will be replaced.",
      s"// Generated from ${WorkspaceLayout.AppContractFile}; local edits will be replaced."
    )

  private def pageLines(useCase: UseCase, contract: Contract): List[String] = useCase match
    case page: UseCase.Navigation =>
      List(
        Option.when(page.shows.nonEmpty)(
          s"Shows: ${contract.shownEntities(page).map(_.title).mkString(", ")}"
        ),
        Option.when(page.triggers.nonEmpty)(
          s"Triggers: ${contract.triggeredCommands(page).map(_.title).mkString(", ")}"
        ),
        Option.when(page.uses.nonEmpty)(
          s"Uses: ${contract.usedQueries(page).map(_.title).mkString(", ")}"
        )
      ).flatten
    case _: UseCase.Operation => Nil

  /** Uses shared naming for scaffold and refresh. */
  def temporalRuleBlock(rule: ContractTemporalRule): String =
    block(
      temporalDeclarationRef(rule),
      List(
        s"Temporal rule: ${rule.title}",
        s"Intent: ${rule.description}",
        s"Structure: ${temporalStructure(rule)}",
        Option
          .when(temporalConditions(rule).nonEmpty)(
            s"Conditions (context, not compared): ${temporalConditions(rule).mkString("; ")}"
          )
          .getOrElse(""),
        s"Events (context, not compared): ${temporalEmissions(rule).toList.mkString(", ")}"
      ).filter(_.nonEmpty)
    )

  private def block(ref: String, lines: List[String]): String =
    (List(
      s"// marcel-contract:start $ref",
      s"// Generated from ${WorkspaceLayout.AppContractFile}; local edits will be replaced."
    ) ++ lines.flatMap(wrap).map("// " + _) ++ List("// marcel-contract:end")).mkString("\n")

  private def wrap(line: String): List[String] =
    line
      .replace('\n', ' ')
      .trim
      .split("\\s+")
      .toList
      .filter(_.nonEmpty)
      .foldLeft(List.empty[String]) {
        case (Nil, word) => List(word)
        case (current :: rest, word) if current.length + word.length + 1 <= 100 =>
          (s"$current $word") :: rest
        case (lines, word) => word :: lines
      }
      .reverse

  private def effectText(effect: Effect, contract: Contract): String =
    def title(node: EntityNamingNode): String =
      contract.entity(node).title.toLowerCase
    effect match
      case e: Effect.Create => s"creates ${title(e)}"
      case e: Effect.Update => s"updates ${title(e)}"
      case e: Effect.Delete => s"deletes ${title(e)}"
      case e: Effect.Transition => s"transitions ${title(e)} (${e.transition})"
      case e: Effect.EmitEvent => s"emits ${e.ref}"
      case e: Effect.RequestEffect => s"requests ${e.ref}"

  private def scheduleText(value: ScheduleMechanism): String = value match
    case ScheduleMechanism.Delayed => "delayed"
    case ScheduleMechanism.Cron => "recurring (cron)"
    case ScheduleMechanism.TemporalRule => "declarative temporal rule"
    case ScheduleMechanism.None => "no temporal automation"

  def temporalDeclarationRef(rule: ContractTemporalRule): String =
    "Temporal" + rule.id.split('-').map(_.capitalize).mkString + "ContractPending"

  private def temporalStructure(rule: ContractTemporalRule): String =
    val base = s"${rule.entity}.${rule.anchor}, key ${rule.key}, ${offsetText(rule.offset)}"
    rule.action match
      case _: TemporalAction.Emit => base
      case TemporalAction.Escalate(steps) =>
        s"$base; steps ${steps.toList.map(step => s"${step.key} (${offsetText(step.offset)})").mkString(", ")}"

  private def temporalConditions(rule: ContractTemporalRule): List[String] =
    rule.conditions.map { condition =>
      val operator = condition.operator match
        case TemporalConditionOperator.Equals => "equals"
        case TemporalConditionOperator.NotEquals => "not equals"
      s"${condition.field} $operator ${condition.state}"
    }

  private def temporalEmissions(rule: ContractTemporalRule): NonEmptyList[String] =
    rule.action match
      case TemporalAction.Emit(emits) => emits.map(_.ref)
      case TemporalAction.Escalate(steps) => steps.flatMap(_.emits.map(_.ref))

  private def offsetText(offset: TemporalOffset): String = offset match
    case TemporalOffset.At => "at"
    case TemporalOffset.Shifted(direction, span) =>
      s"${span.unit.prose(span.amount)} ${direction.prose}"

  private val ManagedBlock =
    """(?m)^[ \t]*// marcel-contract:start ([A-Za-z][A-Za-z0-9]*)[ \t]*\R(?:(?![ \t]*// marcel-contract:end[ \t]*(?:\R|$))[ \t]*//[^\r\n]*(?:\R|$))*[ \t]*// marcel-contract:end[ \t]*(?:\R|$)""".r

  private def removeObsoleteBlocks(source: String, currentRefs: Set[String]): String =
    ManagedBlock.replaceAllIn(
      source,
      found =>
        if currentRefs(found.group(1)) then java.util.regex.Matcher.quoteReplacement(found.matched)
        else ""
    )

  private def replaceForDeclaration(source: String, ref: String, managed: String): String =
    val stripped = ManagedBlock.replaceAllIn(
      source,
      found =>
        if found.group(1) == ref then ""
        else java.util.regex.Matcher.quoteReplacement(found.matched)
    )
    val declaration =
      (s"(?m)^(?:[ \\t]*)(?:(?:final|private|protected)\\s+)*(?:case\\s+class|enum|object|val)\\s+${Regex.quote(ref)}\\b").r
    declaration.findFirstMatchIn(stripped) match
      case Some(found) =>
        stripped.substring(0, found.start) + managed + "\n" + stripped.substring(found.start)
      case None => source
