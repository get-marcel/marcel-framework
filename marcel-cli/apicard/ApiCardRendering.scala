package marcel.cli.apicard

import java.time.Duration
import marcel.policy.PermissionScope
import marcel.appaccess.{ApprovalAuthority, EntryPolicy}
import marcel.cli.contract.model.*
import marcel.cli.naming.CaseName
import marcel.cli.inspection.inventory.*
import marcel.cli.inspection.tasty.*
import marcel.cli.report.*

object ApiCardRendering:

  private val Indent = "  "

  def render(card: ApiCard): String =
    val sections = List(
      heading(card),
      access(card.access),
      entities(card.entities),
      commands(card.commands),
      queries(card.queries),
      liveQueries(card.liveQueries),
      effects(card.effects),
      temporalRules(card.temporalRules),
      writeConstraints(card.writeConstraints),
      enums(card.enums),
      products(card.products),
      errorCatalog(card.errorCatalog),
      outOfScope(card.outOfScope)
    ).filter(_.nonEmpty)
    sections.map(_.mkString("\n")).mkString("\n\n")

  private def plural(count: Int, noun: String): String =
    if count == 1 then s"$count $noun" else s"$count ${noun}s"

  private def heading(card: ApiCard): List[String] =
    List(
      s"Marcel API card v${card.cardVersion} — read from compiled TASTy.",
      List(
        plural(card.entities.size, "entity").replace("entitys", "entities"),
        plural(card.commands.size, "command"),
        plural(card.queries.size, "query").replace("querys", "queries"),
        plural(card.liveQueries.size, "live query").replace("querys", "queries"),
        plural(card.effects.size, "effect")
      ).mkString(", ") + ".",
      "",
      "Wire name = the spec OBJECT's own name, `$` stripped — the rule CommandSpec.name and",
      "QuerySpec.name apply at runtime. It is NEVER the args type's name: a spec may be",
      "`object AvailableSlotsQuery extends PublicQuery[AvailableSlotsArgs, ...]`, and only",
      "`AvailableSlotsQuery` reaches the wire."
    )

  private def access(values: List[ActualAccessDeclaration]): List[String] =
    values.flatMap {
      case ActualAccessDeclaration.Unreadable(reason, source) =>
        List(s"ACCESS  ${at(source)}", s"${Indent}unreadable: ${reason.operatorDescription}")
      case ActualAccessDeclaration.Read(declared, source) =>
        val policy = declared.policy
        val entry = policy.entry match
          case EntryPolicy.InviteOnly => "invite-only"
          case EntryPolicy.OpenSignUp(admitted) =>
            s"open sign-up, granting ${roleList(admitted.values)}"
          case EntryPolicy.ApprovalRequired(admitted) =>
            s"approval required, granting ${roleList(admitted.values)}"
        val approvers = policy.approval match
          case ApprovalAuthority.Undeclared => "marcel:admin holders"
          case ApprovalAuthority.DeclaredFor(approvers) => roleList(approvers.toSortedSet)
        val authorities = policy.authorities.map { authority =>
          val grants = authority.grants
          val invites = if grants.canInvite then "invites" else "does not invite"
          s"$Indent$Indent${CaseName.kebab(authority.role.value)}: $invites, assigns " +
            s"${roleList(grants.assignableRoles.values)}, manages " +
            CaseName.kebab(grants.management.toString)
        }
        List(
          s"ACCESS  ${at(source)}",
          s"${Indent}entry: $entry",
          s"${Indent}applications decided by: $approvers",
          s"${Indent}builder roles: ${(roleNames(declared.builderRoles) :+ "marcel:admin").mkString(", ")}"
        ) ++ Option.when(authorities.nonEmpty)(s"${Indent}people authority:") ++ authorities
    }

  private def roleNames(values: Iterable[PermissionScope]): List[String] =
    values.map(role => CaseName.kebab(role.value)).toList.sorted

  private def roleList(values: Iterable[PermissionScope]): String =
    roleNames(values) match
      case Nil => "no role"
      case names => names.mkString(", ")

  private def field(value: ActualField): String =
    s"$Indent$Indent${value.name.padTo(24, ' ')} ${value.scalaType}"

  private def at(source: SourceLocation): String = s"${source.file}:${source.line}"

  private def accessOf(value: SpecAccess): String =
    value match
      case SpecAccess.Uninspectable =>
        "access: uninspectable (the spec declares no `access` member)"
      case SpecAccess.Declared(ActualAccess.Scoped(scopes, mode)) =>
        val modePrefix =
          if scopes.length == 1 then ""
          else
            mode match
              case ScopeMode.Any => "any-of "
              case ScopeMode.All => "all-of "
        s"access: scoped $modePrefix[${scopes.toSortedSet.mkString(", ")}]"
      case SpecAccess.Declared(ActualAccess.UnreadableScope) => "access: scoped (scope unreadable)"
      case SpecAccess.Declared(access) => s"access: ${access.kind.wireName}"

  private def wireNameOf(value: SpecWireName): String =
    value match
      case SpecWireName.Known(name, WireNameOrigin.Derived) => name
      case SpecWireName.Known(name, WireNameOrigin.Declared) =>
        s"$name (declared: the spec overrides `name`)"
      case SpecWireName.Uninspectable(specRef) =>
        s"<uninspectable> ($specRef overrides `name` with a non-literal expression)"

  private def entities(values: List[CardEntity]): List[String] =
    if values.isEmpty then Nil
    else
      "ENTITIES" :: values.flatMap { entity =>
        val schema = if entity.isInSchema then "in schema" else "NOT in the registered Schema"
        val traits = List(
          Some(schema),
          Some(entity.boundedness.wireName),
          Some(s"read: ${entity.readVisibility.wireName}"),
          entity.ownership.map(field => s"owned by $field")
        ).flatten.mkString(", ")
        val unique = entity.unique.map { key =>
          val normalized = if key.normalized then " (normalized)" else ""
          s"${Indent}${Indent}unique: ${key.fields.mkString(", ")}$normalized"
        }
        val lifecycle = entity.lifecycle.toList.flatMap { value =>
          val header =
            s"$Indent${Indent}lifecycle on ${value.field}: ${value.enumRef}, initial ${value.initial}" +
              (if value.terminal.isEmpty then ""
               else s", terminal ${value.terminal.mkString("/")}")
          val edges = value.transitions.map(edge =>
            s"$Indent$Indent$Indent${edge.id}: ${edge.from.mkString("|")} -> ${edge.to}"
          )
          header :: edges
        }
        (s"$Indent${entity.ref} ($traits)  ${at(entity.source)}" ::
          entity.fields.map(field)) ++ unique ++ lifecycle
      }

  private def errorLines(values: List[CardError]): List[String] =
    if values.isEmpty then Nil
    else List(s"$Indent${Indent}errors: ${values.map(_.code).mkString(", ")}")

  private def commands(values: List[CardCommand]): List[String] =
    if values.isEmpty then Nil
    else
      "COMMANDS — POST /__marcel/commands/<wire name>" :: values.flatMap { command =>
        List(
          s"$Indent${wireNameOf(command.wireName)}  ${at(command.source)}",
          s"$Indent${Indent}spec object: ${command.specRef}",
          s"$Indent${Indent}args type: ${command.argumentsRef}"
        ) ++ command.arguments.map(field) ++
          List(s"$Indent$Indent${accessOf(command.access)}") ++
          errorLines(command.errorCodes) ++
          List(
            s"$Indent${Indent}handler: " +
              (if command.isHandlerRegistered then "registered in AppMain"
               else "NOT registered — the runtime rejects this command")
          )
      }

  private def queries(values: List[CardQuery]): List[String] =
    querySection("QUERIES — POST /__marcel/queries/<wire name>", values)

  private def liveQueries(values: List[CardQuery]): List[String] =
    querySection("LIVE QUERIES — watched by a page over sync, no HTTP route", values)

  private def querySection(title: String, values: List[CardQuery]): List[String] =
    if values.isEmpty then Nil
    else
      title :: values.flatMap { query =>
        List(
          s"$Indent${wireNameOf(query.wireName)}  ${at(query.source)}",
          s"$Indent${Indent}spec object: ${query.specRef}",
          s"$Indent${Indent}args type: ${query.argumentsRef}"
        ) ++ query.arguments.map(field) ++
          List(
            s"$Indent${Indent}result: ${query.resultType.getOrElse("uninspectable")}",
            s"$Indent$Indent${accessOf(query.access)}"
          ) ++ errorLines(query.errorCodes) ++
          List(
            s"$Indent${Indent}handler: " +
              (if query.isHandlerRegistered then "registered in AppMain"
               else "NOT registered — the runtime rejects this query")
          )
      }

  private def deliveryOf(value: EffectDeliveryDeclaration): String =
    value match
      case EffectDeliveryDeclaration.Captured(mode) => s"captured at request, $mode"
      case EffectDeliveryDeclaration.Materialized(mode) => s"materialized at execution, $mode"
      case EffectDeliveryDeclaration.Undeclared =>
        "no inspectable EffectRequestedMeta declaration"

  private def effects(values: List[CardEffect]): List[String] =
    if values.isEmpty then Nil
    else
      "EFFECTS — EffectRequested payloads appended to the log" :: values.flatMap { effect =>
        s"$Indent${effect.ref} (${deliveryOf(effect.delivery)})  ${at(effect.source)}" ::
          effect.fields.map(field)
      }

  private[cli] def offsetOf(millis: Long): String =
    if millis == 0 then "at the anchor"
    else
      val duration = Duration.ofMillis(math.abs(millis))
      val parts = List(
        Option.when(duration.toHours > 0)(s"${duration.toHours}h"),
        Option.when(duration.toMinutesPart > 0)(s"${duration.toMinutesPart}m"),
        Option.when(duration.toSecondsPart > 0)(s"${duration.toSecondsPart}s")
      ).flatten
      val sign = if millis < 0 then "-" else "+"
      s"$sign${if parts.isEmpty then s"${duration.toMillis}ms" else parts.mkString}"

  private def temporalRules(values: List[ActualTemporalRule]): List[String] =
    if values.isEmpty then Nil
    else
      "TEMPORAL RULES" :: values.map { rule =>
        val past = rule.whenAlreadyPast match
          case AlreadyPast.Skip => "skip if already past"
          case AlreadyPast.FireNow => "fire now if already past"
        val registered = if rule.registered then "registered" else "NOT registered"
        s"$Indent${rule.entityRef}.${rule.key}: anchor ${rule.anchor} " +
          s"${offsetOf(rule.offsetMillis)}, $past, $registered  ${at(rule.source)}"
      }

  private def writeConstraints(values: List[ActualWriteConstraint]): List[String] =
    if values.isEmpty then Nil
    else
      "WRITE CONSTRAINTS — row-level rules the writer enforces" :: values.map { constraint =>
        val fields =
          if constraint.fields.isEmpty then "" else s", fields ${constraint.fields.mkString("/")}"
        val verbs = constraint.verbs.map(_.wireName).mkString("/")
        val registered = if constraint.registered then "registered" else "NOT registered"
        s"$Indent${constraint.ruleId} -> ${constraint.code} on ${constraint.entityRef} " +
          s"($verbs$fields), $registered  ${at(constraint.source)}"
      }

  private def enums(values: List[ActualEnum]): List[String] =
    if values.isEmpty then Nil
    else
      "ENUMS" :: values.map(value =>
        s"$Indent${value.ref}: ${value.values.mkString(", ")}  ${at(value.source)}"
      )

  private def products(values: List[ActualProduct]): List[String] =
    if values.isEmpty then Nil
    else
      "PAYLOAD TYPES — non-entity case classes referenced by the surfaces above" ::
        values.flatMap(product => s"$Indent${product.ref}" :: product.fields.map(field))

  private def errorCatalog(values: List[CardError]): List[String] =
    if values.isEmpty then Nil
    else
      "ERROR CODES — every literal OperationError code in the app" :: values.map { entry =>
        val owner = entry.owner.map(value => s" in $value").getOrElse("")
        s"$Indent${entry.code.padTo(32, ' ')} ${entry.variant.wireName}$owner  " +
          at(entry.source)
      }

  private def outOfScope(values: List[CardExclusion]): List[String] =
    if values.isEmpty then Nil
    else
      "NOT IN THIS CARD" :: values.flatMap(exclusion =>
        List(s"$Indent${exclusion.surface}", s"$Indent$Indent${exclusion.reason}")
      )
