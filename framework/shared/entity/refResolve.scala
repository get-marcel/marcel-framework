package marcel.entity

import marcel.core.*
import marcel.read.*

/** Public extensions that turn a typed `RefTo[A]` (or its Option/List shapes) into the resolved
  * entity value, using the contextual `TypedDb` already in scope at the handler boundary.
  *
  * The handler signature `def handle(args, proof, ports)(using db: Db)` puts `Db = TypedDb[Schema]`
  * into implicit scope; `TypedDb` is covariant in `S`, so a `given TypedDb[Schema]` satisfies the
  * `using TypedDb[Any]` request below.
  *
  * `EntityDef[A]` is auto-summoned from `derives MarcelEntity` (see
  * `EntityDef.derivedFromMarcelEntity`), so apps don't pass it explicitly.
  *
  * Returns `None` when the ref doesn't resolve (dangling pointer to a deleted entity, or a
  * malformed instance that fails to decode — both are logged via QueryDiagnostics).
  */
extension [A](ref: RefTo[A])
  def resolve(using db: TypedDb[Any], ed: EntityDef[A]): Option[A] =
    db.rawDb.findByRefTo(ed, ref)

extension [A](maybeRef: Option[RefTo[A]])
  def resolve(using db: TypedDb[Any], ed: EntityDef[A]): Option[A] =
    maybeRef.flatMap(r => db.rawDb.findByRefTo(ed, r))

extension [A](refs: List[RefTo[A]])
  def resolve(using db: TypedDb[Any], ed: EntityDef[A]): List[A] =
    refs.flatMap(r => db.rawDb.findByRefTo(ed, r))
