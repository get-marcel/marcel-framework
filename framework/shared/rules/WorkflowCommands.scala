package marcel.rules

import marcel.core.*
import marcel.entity.*
import marcel.policy.*
import marcel.read.*

import io.circe.{Decoder, Encoder, Json}
import io.circe.syntax.*
import marcel.effects.Clock
import marcel.i18n.{FrameworkCopy, Message}

/** Args of a transition command: just the target row. The transition itself (which edge, who may
  * run it) is baked into the spec obtained via `<Entity>.<transition>.command`.
  */
final case class TransitionArgs[E](id: RefTo[E])

object TransitionArgs:
  given [E]: Encoder[TransitionArgs[E]] = Encoder.instance(a => Json.obj("id" -> a.id.asJson))
  given [E]: Decoder[TransitionArgs[E]] =
    Decoder.instance(_.get[RefTo[E]]("id").map(TransitionArgs(_)))

/** Builds the command spec for one declared workflow transition. NOTHING is registered
  * automatically: declaring a `Transitions` state machine publishes no wire commands. A transition
  * is reachable only through a handler the app registers explicitly — either one extending the
  * transition's spec (so validate/access/guard stay declared once):
  *
  * {{{
  * object TicketApproveHandler extends Handler(Ticket.approve.command):
  *   def handle(args, actor, ports)(using db: Db) = ...
  * }}}
  *
  * or a use-case command with its own spec that emits `Ticket.approve.draft(id)`. Either way the
  * writer still enforces the edge itself — the spec is convenience, not the enforcement point.
  */
object WorkflowCommands:

  def draftFor[E, S0](
      ed: EntityDef[E],
      stateMachine: Transitions[E, S0],
      transition: WorkflowTransition[E, S0],
      id: RefTo[E]
  ): EventDraft =
    val declared = requireDeclared(ed, stateMachine, transition)
    EventDraft.FieldUpdated(
      ed.name,
      id.toRef,
      Map(stateMachine.fieldName -> Json.fromString(declared.to.toString)),
      transition = Some(declared.name)
    )

  /** `ticket` + `approve` -> `TicketApproveCommand` — the RESERVED wire name for this edge's door
    * (the Command suffix is part of the wire name, same convention as hand-written specs). Used by
    * `specFor`, so a handler extending `Ticket.approve.command` registers under this name.
    */
  def commandName(entity: EntityName, transitionName: String): CommandName =
    val transitionRef =
      transitionName.split('-').toList.filter(_.nonEmpty).map(_.capitalize).mkString
    CommandName(s"${entity.value.capitalize}${transitionRef}Command")

  def specFor[E, S0](
      ed: EntityDef[E],
      stateMachine: Transitions[E, S0],
      transition: WorkflowTransition[E, S0]
  ): CommandSpec[Any, Any, TransitionArgs[E], Unit] =
    // The DECLARED instance owns the door's policy, never the one handed in: a re-spelled homonym
    // ("admin-cancel", same edge, default `authenticated` instead of the declared admin scope)
    // would otherwise register the reserved command name with weaker access than the state machine
    // declares — and slip past the anonymous-access ban `Transitions` enforces on the declaration.
    val t = requireDeclared(ed, stateMachine, transition)
    val wf = stateMachine.workflowDef
    val tdefs = wf.transitions.filter(_.name == t.name)

    new CommandSpec[Any, Any, TransitionArgs[E], Unit]:
      override val name: CommandName = commandName(ed.name, t.name)

      def access: AccessRule[Any, Any, TransitionArgs[E], Unit] =
        AccessRule { (args, ctx) =>
          decodeRow(ed, ctx.db, args.id) match
            // Missing row: let `validate` report NOT_FOUND instead of masking it as FORBIDDEN.
            case None => Nil
            case Some(row) =>
              val errs = t.access.authorize(row, ctx)
              if errs.nonEmpty then errs
              else if t.guard(row, ctx) then Nil
              else
                List(
                  OperationError.Permission(
                    FrameworkErrors.Forbidden,
                    Message(
                      FrameworkCopy.transitionForbidden,
                      "transition" -> t.name,
                      "entity" -> ed.name.value
                    )
                  )
                )
        }

      def validate(
          args: TransitionArgs[E],
          db: TypedDb[Any],
          clock: Clock
      ): List[OperationError] =
        rawRow(ed, db, args.id) match
          case None =>
            List(
              OperationError.Reference(
                ed.name,
                args.id.toRef,
                FrameworkErrors.NotFound,
                Message(FrameworkCopy.entityNotFound, "entity" -> ed.name.value)
              )
            )
          case Some(data) =>
            data.get(wf.field).flatMap(_.asString) match
              case Some(current) if tdefs.exists(_.from == current) => Nil
              case Some(current) =>
                List(
                  OperationError.Conflict(
                    Some(wf.field),
                    FrameworkErrors.IllegalTransition,
                    Message(
                      FrameworkCopy.transitionIllegalFromState,
                      "transition" -> t.name,
                      "entity" -> ed.name.value,
                      "state" -> current,
                      "allowed" -> tdefs.map(_.from).mkString(", ")
                    )
                  )
                )
              // No current state: the writer rejects this write and boot rejects such rows —
              // mirror the rejection here so the optimistic client never shows a false success.
              case None =>
                List(
                  OperationError.Conflict(
                    Some(wf.field),
                    FrameworkErrors.WorkflowStateMissing,
                    Message(FrameworkCopy.workflowStateMissing, "entity" -> ed.name.value)
                  )
                )

      def optimisticHint(args: TransitionArgs[E], db: TypedDb[Any]): List[EventDraft] =
        List(draftFor(ed, stateMachine, t, args.id))

  /** The declaration mismatch, if any, between a transition VALUE and the state machine registered
    * for the entity — wire-level so every consumer can use it (`.draft`/`.command` here,
    * `OnTransition`'s subscription on the JVM side).
    *
    * A transition is only usable through the state machine that declares it: `.draft`/`.command`
    * summon the `given` workflow of the entity, so a transition built for another state machine (or
    * edited after the state machine was declared) would otherwise emit an edge the writer has no
    * rule for — a label the writer rejects at append time, or worse, an edge silently attributed to
    * a homonym. The identity checked is the full `(name, sources, target)`, since parallel edges
    * share the move.
    */
  def declarationError(
      entity: EntityName,
      workflow: Option[WorkflowDef],
      name: String,
      from: List[String],
      to: String
  ): Option[String] =
    workflow match
      case None =>
        Some(s"${entity.value} declares no workflow, so transition '$name' cannot belong to it")
      case Some(wf) =>
        val (sources, targets) = wf.endpointsOf(name)
        if sources == from.toSet && targets == Set(to) then None
        else
          val known = wf.transitions
            .groupBy(_.name)
            .toList
            .sortBy((declaredName, _) => declaredName)
            .map((declaredName, edges) =>
              s"$declaredName (${edges.map(_.from).mkString("/")} -> ${edges.head.to})"
            )
            .mkString(", ")
          Some(
            s"transition '$name' (${from.mkString("/")} -> $to) is not part of " +
              s"${entity.value}'s declared workflow — declared: $known"
          )

  /** The state machine's own instance of `t`, or a loud failure when `t` is not one of its
    * declarations. Callers must use the returned value: only the declared instance carries the
    * access and guard the state machine validated at construction.
    */
  private def requireDeclared[E, S0](
      ed: EntityDef[E],
      stateMachine: Transitions[E, S0],
      t: WorkflowTransition[E, S0]
  ): WorkflowTransition[E, S0] =
    declarationError(
      ed.name,
      Some(stateMachine.workflowDef),
      t.name,
      t.from.map(_.toString),
      t.to.toString
    ) match
      case Some(message) => throw IllegalArgumentException(message)
      case None =>
        stateMachine
          .named(t.name)
          .getOrElse(
            throw IllegalArgumentException(
              s"transition '${t.name}' is declared in ${ed.name.value}'s workflow definition but " +
                "absent from the typed state machine — the state machine and its WorkflowDef disagree"
            )
          )

  private def rawRow[E](
      ed: EntityDef[E],
      db: TypedDb[Any],
      id: RefTo[E]
  ): Option[Map[String, Json]] =
    db.rawDb.get(ed.name).flatMap(_.get(id.toRef))

  private def decodeRow[E](ed: EntityDef[E], db: TypedDb[Any], id: RefTo[E]): Option[E] =
    rawRow(ed, db, id).flatMap(data => ed.decoder.decodeJson(Json.fromFields(data)).toOption)

/** Typesafe handle on one transition: declare transitions as named vals on the companion, pass them
  * to `Transitions(...)`, and reference `Ticket.approve.command` — a typo is a compile error
  * (`value aprove is not a member`), unlike the stringly `workflow.command("aprove")` which only
  * fails at wiring time.
  *
  * {{{
  * object Ticket extends MarcelEntityCompanion[Ticket]:
  *   val submit = transition[Ticket, TicketStatus]("submit", from = Draft, to = Submitted)
  *   val approve = transition[Ticket, TicketStatus]("approve", from = Submitted, to = Approved,
  *     access = AccessRule.requireScope(Scope.Approver))
  *   given workflow: Transitions[Ticket, TicketStatus] =
  *     Transitions[Ticket, TicketStatus](_.status)(initial = Draft, submit, approve)(
  *       terminal = Set(Approved))
  * }}}
  */
extension [E, S0](t: WorkflowTransition[E, S0])
  /** Persist this declared transition from a custom handler without reconstructing its wire field,
    * target value, or audit label by hand.
    */
  def draft(id: RefTo[E])(using
      m: MarcelEntity[E],
      wf: EntityWorkflow[E]
  ): EventDraft =
    val stateMachine = wf.typed.asInstanceOf[Transitions[E, S0]]
    WorkflowCommands.draftFor(m.entityDef, stateMachine, t, id)

  def command(using
      m: MarcelEntity[E],
      wf: EntityWorkflow[E]
  ): CommandSpec[Any, Any, TransitionArgs[E], Unit] =
    val stateMachine = wf.typed.asInstanceOf[Transitions[E, S0]]
    WorkflowCommands.specFor(m.entityDef, stateMachine, t)
