package marcel.simulator

import marcel.core.{CommandName, EntityName, QueryName}
import marcel.entity.MarcelEntity

import scala.annotation.implicitNotFound

@implicitNotFound(
  "No EntityNameOf[${E}] in scope. The simulator identifies created entities by their app-schema " +
    "name, so ${E} must be an entity the app declares (a case class that `derives MarcelEntity`)."
)
final class EntityNameOf[E](val value: EntityName)

object EntityNameOf:
  def apply[E](value: EntityName): EntityNameOf[E] = new EntityNameOf[E](value)

  given derived[E](using entity: MarcelEntity[E]): EntityNameOf[E] =
    new EntityNameOf[E](entity.entityDef.name)

@implicitNotFound(
  "No CommandNameOf[${P}] in scope. The simulator posts commands by their registered wire name, " +
    "so ${P} must be a command the app declares."
)
final class CommandNameOf[P](val value: CommandName)

object CommandNameOf:
  def apply[P](value: CommandName): CommandNameOf[P] = new CommandNameOf[P](value)

  inline given derived[P]: CommandNameOf[P] = ${ CommandNameMacro.deriveCommandName[P] }

/** A query's wire name and its result type, both read off the `QuerySpec` companion of the args
  * type `A` — what lets `.query(actor, GetOpenSlotsQuery(...), as = "grid")` type a later
  * `world.value("grid")` without the author naming either. `Result` is a type member because
  * nothing in the args type's structure reveals it; only the macro can supply it.
  *
  * The `@implicitNotFound` below, not [[QuerySpecMacro]]'s own messages, is what a `.query(...)`
  * call site reads, so this one carries the fix.
  */
@implicitNotFound(
  "${A} is not a query's args type, so the simulator cannot post it by name.\n" +
    "A query is a `case class ${A}` plus an `object ${A} extends QuerySpec[Schema, AuthContext, " +
    "${A}, Proof, Result]` next to it (usually through the app's `AuthedQuery` / `PublicQuery` " +
    "alias). If ${A} is a COMMAND's args, the step is `.command(...)`, not `.query(...)`."
)
sealed trait QuerySpecOf[A]:
  type Result
  def name: QueryName

object QuerySpecOf:

  /** The only implementation. Public because the macro emits a call to [[of]] into app code. */
  final class Derived[A, R](val name: QueryName) extends QuerySpecOf[A]:
    type Result = R

  def of[A, R](name: QueryName): Derived[A, R] = new Derived[A, R](name)

  /** `transparent` on purpose: a non-transparent given would widen the macro's `Derived[A, R]` to
    * the declared `QuerySpecOf[A]`, leaving `querySpec.Result` abstract at every call site.
    */
  transparent inline given derived[A]: QuerySpecOf[A] = ${ QuerySpecMacro.deriveQuerySpec[A] }
