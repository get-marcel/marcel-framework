package marcel.entity

import marcel.core.EntityDef
import marcel.macros.SchemaEntitiesMacro
import marcel.policy.EntityPolicyRegistry

/** Bridge between a named-tuple schema (e.g. `(projects: Project, users: User)`) and the framework
  * runtime. `Schema.entitiesOf[S]` produces the `List[EntityDef[?]]` the runtime needs to register
  * — derived purely from the schema type via the schema-entities macro, no manual list.
  *
  * Pairs with `TypedDb[S]`: the same schema declaration drives both the typed Db view (queries via
  * `db.<label>`) and the runtime registration (writes).
  */
object Schema:
  /** Build the list of `EntityDef[?]` registered for the given schema. Reads each element type from
    * the named tuple and summons its `MarcelEntity[X]` instance.
    *
    * Example:
    * {{{
    * type Schema = (projects: Project, users: User)
    * val entities: List[EntityDef[?]] = Schema.entitiesOf[Schema]
    * }}}
    *
    * Result preserves the order of the named tuple labels.
    */
  inline def entitiesOf[S](using
      policies: EntityPolicyRegistry = EntityPolicyRegistry.empty
  ): List[EntityDef[?]] =
    ${ SchemaEntitiesMacro.entitiesOfWithPoliciesImpl[S]('policies) }

/** Derived on first read, so a bad registry fails the reader, not the app. */
final class SchemaEntities[S](deriveList: => List[EntityDef[?]]):
  lazy val list: List[EntityDef[?]] = deriveList

object SchemaEntities:
  inline given derived[S](using policies: EntityPolicyRegistry): SchemaEntities[S] =
    new SchemaEntities[S](Schema.entitiesOf[S](using policies))
