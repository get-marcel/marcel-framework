package marcel.rules

import marcel.core.*
import marcel.entity.*
import marcel.macros.*
import marcel.policy.*
import marcel.read.*

import scala.deriving.Mirror
import scala.compiletime.{erasedValue, summonInline}

/** One edge of an entity's lifecycle state machine, in wire form (status values as the strings the
  * enum codec writes). `name` doubles as the audit label recorded on the `FieldUpdated` event and
  * as the stem of the transition's reserved command wire name (`WorkflowCommands.commandName`),
  * used by handlers that opt in via `<Entity>.<transition>.command`.
  *
  * The edge's identity is the FULL triple `(from, to, name)`: several named transitions may share
  * the same move when they mean different things — because of who performs it or of the
  * circumstance it happens in (`customer-cancel`, `admin-cancel` and an `expire-cancel` emitted by
  * a job all go `Confirmed -> Cancelled`). `name` is what tells them apart on the audit trail, in
  * `OnTransition` dispatch, and in `TransitionFactPolicy`.
  */
final case class TransitionDef(name: String, from: String, to: String)

/** Untyped, serializable view of an entity's lifecycle state machine. Carried on
  * `EntityDef.workflow` so the writer — which only knows `RawDb` and JSON — can enforce edge
  * legality, terminal freeze, and initial state on EVERY write path (commands, generic updates,
  * migrations, cascades, delayed/cron emissions). Built from the typed `Transitions[E, Status]`
  * declared on the entity companion; never constructed by hand in app code.
  */
final case class WorkflowDef(
    field: String,
    initial: String,
    transitions: List[TransitionDef],
    terminal: Set[String],
    deletableFrom: Option[Set[String]] = None
):
  /** Every state the state machine mentions. Rows must live inside this set (boot backstop). */
  lazy val states: Set[String] =
    transitions.iterator.flatMap(t => Iterator(t.from, t.to)).toSet + initial ++ terminal

  /** Every transition declaring this move — more than one when parallel edges share it. Empty means
    * the move is not a declared edge at all.
    */
  def edgesFor(from: String, to: String): List[TransitionDef] =
    transitions.filter(t => t.from == from && t.to == to)

  def edgeNamed(from: String, to: String, name: String): Option[TransitionDef] =
    transitions.find(t => t.from == from && t.to == to && t.name == name)

  /** Every source state the transition named `name` moves from, and every target it moves to (one
    * target unless the declaration is inconsistent) — the wire-level identity of a declared edge.
    */
  def endpointsOf(name: String): (Set[String], Set[String]) =
    val named = transitions.filter(_.name == name)
    (named.map(_.from).toSet, named.map(_.to).toSet)

/** Structural marker the entity-derivation macro summons to pick up the companion's workflow
  * declaration. `Transitions[E, Status]` is the only implementation; the indirection exists so the
  * macro can summon by the entity type alone without knowing `Status`.
  */
sealed trait EntityWorkflow[E]:
  def workflowDef: WorkflowDef
  def typed: Transitions[E, ?]

/** One typed transition: the edge plus who may run it. Declaring a transition publishes NOTHING —
  * `access`/`guard` are enforced if and only if a command consumes them, i.e. a handler built on
  * `<Entity>.<transition>.command` (they are also mirrored by the UI via `enabled` to
  * enable/disable action buttons); the writer enforces only the edge itself, so even hand-rolled
  * updates cannot make an illegal move.
  *
  * `access` must not be anonymously reachable (`Transitions` construction rejects it): a transition
  * command authorizes by id alone, so an anonymous rule would be a bearer-of-id hole. Anonymous
  * flows belong in a hand-written command; the writer still accepts the edge from that handler.
  *
  * `access` and `guard` are typed against `Any` schema/auth-context on purpose: the declaration
  * lives on the entity companion, where the app's `Schema` type does not exist yet. Rules that need
  * db reads beyond the row belong in the body of the handler that owns the edge.
  */
final case class WorkflowTransition[E, Status](
    name: String,
    from: List[Status],
    to: Status,
    access: AccessRule[Any, Any, E, Any],
    guard: (E, AccessCtx[Any, Any]) => Boolean
)

/** Builder for one workflow edge. Reads naturally inside a `Transitions(...)` declaration:
  *
  * {{{
  * transition("approve", from = Submitted, to = Approved,
  *   access = AccessRule.requireScope(Scope.Approver),
  *   guard = (t, ctx) => ctx.actor.exists(a => t.assigneeId.contains(a.id)))
  * }}}
  */
def transition[E, Status](
    name: String,
    from: Status,
    to: Status,
    access: AccessRule[Any, Any, E, Any] = AccessRule.authenticated[Any, E],
    guard: (E, AccessCtx[Any, Any]) => Boolean = Transitions.noGuard[E]
): WorkflowTransition[E, Status] =
  WorkflowTransition(name, List(from), to, access, guard)

/** Multi-source form of [[transition]]. It still represents one logical transition and therefore
  * derives one command name; the command is legal from every state in `from`.
  */
def transition[E, Status](
    name: String,
    from: List[Status],
    to: Status
): WorkflowTransition[E, Status] =
  WorkflowTransition(name, from, to, AccessRule.authenticated[Any, E], Transitions.noGuard[E])

/** Multi-source form with explicit access and guard. Defaults stay on the single-source overload to
  * preserve its existing call ergonomics without Scala's overloaded-default ambiguity.
  */
def transition[E, Status](
    name: String,
    from: List[Status],
    to: Status,
    access: AccessRule[Any, Any, E, Any],
    guard: (E, AccessCtx[Any, Any]) => Boolean
): WorkflowTransition[E, Status] =
  WorkflowTransition(name, from, to, access, guard)

/** The typed lifecycle state machine for entity `E` over its enum status field. Declared once as a
  * `given` on the entity companion:
  *
  * {{{
  * enum TicketStatus derives EnumCodec:
  *   case Draft, Submitted, Approved, Rejected
  *
  * object Ticket extends MarcelEntityCompanion[Ticket]:
  *   val submit = transition("submit", from = TicketStatus.Draft, to = TicketStatus.Submitted)
  *   val approve = transition("approve", from = TicketStatus.Submitted, to = TicketStatus.Approved)
  *   val reject = transition("reject", from = TicketStatus.Submitted, to = TicketStatus.Rejected)
  *
  *   given workflow: Transitions[Ticket, TicketStatus] =
  *     Transitions[Ticket, TicketStatus](_.status)(
  *       initial = TicketStatus.Draft,
  *       submit,
  *       approve,
  *       reject
  *     )(terminal = Set(TicketStatus.Approved, TicketStatus.Rejected))
  * }}}
  *
  * What you get from the one declaration:
  *   - writer enforcement of edge legality / terminal freeze / initial state on every write path;
  *   - a reusable spec per transition (`Ticket.approve.command`) for the handler that owns the
  *     edge, and `Ticket.approve.draft(id)` to emit the move without hand-rolling the patch;
  *   - the transition name recorded on the `FieldUpdated` event (audit trail);
  *   - UI affordances: only the legal next actions for a row + actor render as buttons.
  *
  * Declaring the state machine publishes NO wire commands — a transition is reachable only through
  * a handler the app registers explicitly, so every write path is a file in the diff.
  *
  * Several transitions MAY declare the same `from -> to` move when they mean different things —
  * `customer-cancel` (authenticated owner + a 3h window), `admin-cancel` (admin scope) and
  * `expire-cancel` (emitted by a job when the hold lapses) all moving `Confirmed -> Cancelled`.
  * Each keeps its own name, access, guard and derived command, and every write performing that move
  * must carry the label of the edge it performs.
  *
  * Construction fails loudly (at companion init, surfaced by boot/tests) on duplicate names, a
  * transition repeating a source state, outgoing edges from terminal states, enum cases the state
  * machine never mentions — an unmentioned case is almost always a forgotten transition — or a
  * transition whose `access` is anonymously reachable (bearer-of-id hole; see
  * [[WorkflowTransition]]).
  */
final class Transitions[E, Status] @scala.annotation.publicInBinary private[marcel] (
    val fieldName: String,
    val read: E => Status,
    val initial: Status,
    val transitions: List[WorkflowTransition[E, Status]],
    val terminal: Set[Status],
    val deletableFrom: Option[Set[Status]],
    val allStates: List[Status]
) extends EntityWorkflow[E]:

  private def wire(s: Status): String = s.toString

  require(transitions.nonEmpty, "Transitions: declare at least one transition")
  require(
    transitions.forall(_.from.nonEmpty),
    "Transitions: every transition must declare at least one source state"
  )
  require(
    transitions.map(_.name).distinct.sizeIs == transitions.size,
    s"Transitions: duplicate transition names: ${duplicates(transitions.map(_.name))}"
  )
  require(
    transitions.forall(t => t.from.distinct.sizeIs == t.from.size),
    "Transitions: transition(s) " +
      transitions
        .filter(t => t.from.distinct.sizeIs != t.from.size)
        .map(_.name)
        .mkString("'", "', '", "'") + " repeat a source state"
  )
  require(
    transitions.forall(t => t.from.forall(from => !terminal.contains(from))),
    s"Transitions: terminal states cannot have outgoing transitions: " +
      transitions.filter(t => t.from.exists(terminal.contains)).map(_.name).mkString(", ")
  )
  locally {
    val mentioned = transitions.iterator.flatMap(t => t.from.iterator ++ Iterator(t.to)).toSet
      + initial ++ terminal
    val unmentioned = allStates.filterNot(mentioned.contains)
    require(
      unmentioned.isEmpty,
      s"Transitions: enum case(s) ${unmentioned.mkString(", ")} play no role in the workflow — " +
        "add a transition, mark them terminal, or make one the initial state"
    )
  }
  locally {
    // `anonReachable` (not a constructor-only marker) so the ban survives combinators:
    // `public.and(...)` is still anonymously reachable and still rejected. Custom rules
    // (`AccessRule.apply`/`proving`/`when`) are conservatively anon-reachable, so they are
    // rejected here too — a rule the framework cannot inspect cannot guard a bearer-of-id door.
    val anonymous = transitions.filter(_.access.anonReachable).map(_.name)
    require(
      anonymous.isEmpty,
      s"Transitions: transition(s) ${anonymous.mkString("'", "', '", "'")} are anonymously " +
        "reachable — a transition command authorizes by id alone, which is a bearer-of-id hole. " +
        "Anonymous flows belong in a custom command; the writer still accepts the edge from " +
        "that handler."
    )
  }

  def typed: Transitions[E, ?] = this

  def named(name: String): Option[WorkflowTransition[E, Status]] =
    transitions.find(_.name == name)

  /** The transitions legal for `row` right now, for this `actor` — a UI hint for rendering action
    * buttons: legal edge from the current state, plus the transition's declared `access` and
    * `guard`. It describes legal EDGES, not endpoints — the server-side counterpart is whatever
    * command owns the edge, so a rendered button dispatches that command (typically one built on
    * `<Entity>.<transition>.command`, which enforces the same access/guard). Terminal rows return
    * `Nil` by construction (no outgoing edges).
    *
    * Anonymous access is banned on transitions, so `enabled(row, None, db)` is always `Nil`.
    * Existing-entity transitions require an authenticated identity or another explicit,
    * non-anonymous authorization rule.
    */
  def enabled(
      row: E,
      actor: Option[User],
      db: TypedDb[Any]
  ): List[WorkflowTransition[E, Status]] =
    val current = read(row)
    val ctx = AccessCtx[Any, Any](actor, db, ())
    transitions.filter(t =>
      t.from.contains(current) && t.access.allows(row, ctx) && t.guard(row, ctx)
    )

  /** The command spec for the transition named `name`, for a handler that opts in to owning the
    * edge (nothing is registered automatically). Stringly variant of `<transitionVal>.command`;
    * fails loudly (at handler wiring time, i.e. app boot or test) when the name doesn't exist.
    * Prefer declaring transitions as named vals on the companion and using `Ticket.approve.command`
    * — a typo there is a compile error.
    */
  def command(name: String)(using
      m: MarcelEntity[E]
  ): CommandSpec[Any, Any, TransitionArgs[E], Unit] =
    named(name) match
      case Some(t) => WorkflowCommands.specFor(m.entityDef, this, t)
      case None =>
        throw IllegalArgumentException(
          s"no transition named '$name' — declared: ${transitions.map(_.name).mkString(", ")}"
        )

  val workflowDef: WorkflowDef = WorkflowDef(
    field = fieldName,
    initial = wire(initial),
    transitions =
      transitions.flatMap(t => t.from.map(from => TransitionDef(t.name, wire(from), wire(t.to)))),
    terminal = terminal.map(wire),
    deletableFrom = deletableFrom.map(_.map(wire))
  )

  private def duplicates(names: List[String]): String =
    names.groupBy(identity).collect { case (n, hits) if hits.size > 1 => n }.mkString(", ")

object Transitions:

  def noGuard[E]: (E, AccessCtx[Any, Any]) => Boolean = (_, _) => true

  /** Entry point. `field` must be a direct selector on the entity (`_.status`) whose type is a
    * parameterless Scala 3 enum — the macro extracts the field name at compile time and rejects
    * anything else. `initial`/`from`/`to`/`terminal` reference the enum cases themselves, so
    * unknown states are unrepresentable.
    */
  inline def apply[E, Status <: scala.reflect.Enum](inline field: E => Status)(
      initial: Status,
      transitions: WorkflowTransition[E, Status]*
  )(
      terminal: Set[Status] = Set.empty,
      deletableFrom: Option[Set[Status]] = None
  )(using m: Mirror.SumOf[Status]): Transitions[E, Status] =
    new Transitions(
      WorkflowMacros.fieldNameOf(field),
      field,
      initial,
      transitions.toList,
      terminal,
      deletableFrom,
      casesOf[m.MirroredElemTypes, Status]
    )

  private inline def casesOf[T <: Tuple, Status]: List[Status] =
    inline erasedValue[T] match
      case _: EmptyTuple => Nil
      case _: (h *: t) =>
        summonInline[ValueOf[h]].value.asInstanceOf[Status] :: casesOf[t, Status]

/** Boot-time backstop for workflow declarations, mirroring `Uniqueness.validateState`: after replay
  * (and migrations), every row of a workflow-bearing entity must sit in a state the state machine
  * mentions, the declared field must be an enum field whose values cover the state machine's
  * states, and a declared enum default must equal the state machine's initial state. Violations
  * fail boot loudly — a newly declared state machine that contradicts historical data is a bug in
  * the declaration (or a missing migration), not something to limp past.
  */
object Workflow:

  def validateState(
      defs: Map[EntityName, EntityDef[?]],
      state: RawDb
  ): Either[String, Unit] =
    defs.values.foldLeft[Either[String, Unit]](Right(())) { (accE, ed) =>
      accE.flatMap(_ => validateEntity(ed, state))
    }

  private def validateEntity(ed: EntityDef[?], state: RawDb): Either[String, Unit] =
    ed.workflow match
      case None => Right(())
      case Some(wf) =>
        for
          _ <- validateFieldShape(ed, wf)
          _ <- validateRows(ed, wf, state)
        yield ()

  private def validateFieldShape(ed: EntityDef[?], wf: WorkflowDef): Either[String, Unit] =
    ed.fields.get(wf.field) match
      case None =>
        Left(s"workflow on ${ed.name.value}: field '${wf.field}' does not exist")
      case Some(FieldDef.Enum(_, _, values, default)) =>
        val unknown = wf.states.diff(values.toSet)
        if unknown.nonEmpty then
          Left(
            s"workflow on ${ed.name.value}: state(s) ${unknown.mkString(", ")} are not values " +
              s"of enum field '${wf.field}'"
          )
        else
          default match
            case Some(d) if d != wf.initial =>
              Left(
                s"workflow on ${ed.name.value}: enum default '$d' contradicts the workflow " +
                  s"initial state '${wf.initial}'"
              )
            case _ => Right(())
      case Some(_) =>
        Left(s"workflow on ${ed.name.value}: field '${wf.field}' must be an enum field")

  private def validateRows(
      ed: EntityDef[?],
      wf: WorkflowDef,
      state: RawDb
  ): Either[String, Unit] =
    // A row MISSING the workflow field is as offending as one in an unmentioned state: the
    // writer cannot enforce edges from an unknown state, so tolerating such rows would let a
    // transition command jump straight to any state. Migrations run before this check, so a
    // backfill migration is the sanctioned fix.
    val rows = state.getOrElse(ed.name, Map.empty)
    val offending = rows.iterator
      .flatMap { case (ref, data) =>
        data.get(wf.field).flatMap(_.asString) match
          case Some(v) if !wf.states.contains(v) => Iterator((ref, s"in '$v'"))
          case Some(_) => Iterator.empty
          case None => Iterator((ref, s"missing '${wf.field}'"))
      }
      .take(3)
      .toList
    if offending.isEmpty then Right(())
    else
      val sample = offending.map((r, v) => s"${r.value} $v").mkString("; ")
      Left(
        s"workflow on ${ed.name.value}: existing row(s) sit outside the state machine — $sample. " +
          "Declare those states or backfill the rows via a migration."
      )
