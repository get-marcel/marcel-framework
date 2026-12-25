package marcel.macros

import marcel.core.{EntityDef, RefTo}
import marcel.entity.MarcelEntity
import marcel.policy.EntityPolicyRegistry

import scala.deriving.Mirror
import scala.quoted.*

/** Macro for `Schema.entitiesOf[S]`. Walks the schema's `Mirror.ProductOf` for element types,
  * summons `given MarcelEntity[X]` for each, and emits
  * `List(MarcelEntity.of[X1].asInstanceOf[EntityDef[?]],
  * MarcelEntity.of[X2].asInstanceOf[EntityDef[?]], ...)`.
  *
  * Also runs the **back-ref accessor lint**: for every entity `T` in the schema, scans every other
  * entity `S` for fields of type `RefTo[T]` / `Option[RefTo[T]]` / `List[RefTo[T]]`. If exactly one
  * such field exists in `S`, `T` must declare a method `def <sLabel>(using db: Db): List[S]` (the
  * schema label of `S` is the canonical plural). Multiple fields targeting `T` from the same `S` is
  * ambiguous — error with explicit-accessor suggestion. The framework enforces the convention
  * rather than auto-generating; bodies live in user code where they're readable when debugging.
  */
object SchemaEntitiesMacro:

  def entitiesOfWithPoliciesImpl[S: Type](
      policies: Expr[EntityPolicyRegistry]
  )(using Quotes): Expr[List[EntityDef[?]]] =
    '{ $policies.applyTo(${ entitiesOfImpl[S] }) }

  def entitiesOfImpl[S: Type](using q: Quotes): Expr[List[EntityDef[?]]] =
    import q.reflect.*

    val mirrorTpe = TypeRepr.of[Mirror.ProductOf[S]]
    val mirrorTerm = Implicits.search(mirrorTpe) match
      case s: ImplicitSearchSuccess => s.tree
      case _: ImplicitSearchFailure =>
        report.errorAndAbort(
          s"Schema.entitiesOf[${TypeRepr.of[S].show}] requires a Mirror.ProductOf — declare the schema " +
            s"as a named tuple, e.g. `type Schema = (items: Item, users: User)`."
        )

    val labels = readStringTuple(TypeSelect(mirrorTerm, "MirroredElemLabels").tpe)
    val elemTypes = readTypeTuple(TypeSelect(mirrorTerm, "MirroredElemTypes").tpe)

    // Reachability runs first: a RefTo target missing from the schema would cause the back-ref
    // pass to silently skip checking accessors on the missing entity. Surfacing the schema gap
    // first gives a cleaner pointer ("add User to Schema") than letting downstream errors fire.
    validateSchemaReachability(labels, elemTypes)

    validateBackRefAccessors(labels, elemTypes)

    val entityDefExprs: List[Expr[EntityDef[?]]] = elemTypes.map { t =>
      t.asType match
        case '[a] =>
          val me = Expr
            .summon[MarcelEntity[a]]
            .getOrElse(
              report.errorAndAbort(
                s"Schema.entitiesOf: no `given MarcelEntity[${t.show}]` in scope. " +
                  s"Add `derives MarcelCodec, MarcelEntity` to the case class."
              )
            )
          '{ ${ me }.entityDef.asInstanceOf[EntityDef[?]] }
    }

    '{ List(${ Varargs(entityDefExprs) }*) }

  /** For each target entity T in the schema, find every other entity S that has at least one field
    * referencing T via `RefTo[T]`, `Option[RefTo[T]]`, or `List[RefTo[T]]`. Group fields by source
    * entity:
    *
    *   - 0 refs from S → no back-ref accessor needed; nothing to do.
    *   - 1 ref from S → T must declare `def <sLabel>(using db: Db): List[S]`. The schema label for
    *     S is the canonical plural — no inflection rules.
    *   - 2+ refs from S → ambiguous; T must declare explicit accessors with names of the user's
    *     choosing. Error fires with a suggestion that mentions every offending field name.
    */
  private def validateBackRefAccessors(using
      q: Quotes
  )(
      labels: List[String],
      elemTypes: List[q.reflect.TypeRepr]
  ): Unit =
    import q.reflect.*
    val refToSym = TypeRepr.of[RefTo[Any]].typeSymbol
    val optSym = TypeRepr.of[Option[Any]].typeSymbol
    val listSym = TypeRepr.of[List[Any]].typeSymbol

    def isRefTo(t: TypeRepr, target: TypeRepr): Boolean =
      t.dealias match
        case AppliedType(ctor, List(arg)) if ctor.typeSymbol == refToSym =>
          arg =:= target
        case _ => false

    def fieldRefersTo(ftype: TypeRepr, target: TypeRepr): Boolean =
      ftype.dealias match
        case AppliedType(ctor, List(inner))
            if ctor.typeSymbol == optSym || ctor.typeSymbol == listSym =>
          isRefTo(inner, target)
        case t =>
          isRefTo(t, target)

    val pairs: List[(String, TypeRepr)] = labels.zip(elemTypes)

    pairs.foreach { case (_, tType) =>
      val tSym = tType.typeSymbol

      // Collect (sLabel, sType, fieldName) for every field of every other entity that points at T.
      val backRefs: List[(String, TypeRepr, String)] = pairs.flatMap {
        case (_, sType) if sType.typeSymbol == tSym => Nil
        case (sLabel, sType) =>
          sType.typeSymbol.caseFields.collect {
            case f if fieldRefersTo(sType.memberType(f), tType) =>
              (sLabel, sType, f.name)
          }
      }

      backRefs.groupBy(_._1).foreach { case (sLabel, hits) =>
        val sType = hits.head._2
        val sSym = sType.typeSymbol
        if hits.size == 1 then
          // Unambiguous — accessor name is the schema label for S.
          if tSym.declaredMethod(sLabel).isEmpty then
            val fieldName = hits.head._3
            report.errorAndAbort(
              s"""Schema.entitiesOf: ${tSym.name} is referenced from ${sSym.name}.$fieldName but
                 |  has no back-ref accessor '$sLabel'. The framework enforces the convention
                 |  rather than auto-generating, so the body is readable when debugging.
                 |
                 |  Add to ${tSym.name}:
                 |    def $sLabel(using db: Db): List[${sSym.name}] =
                 |      db.$sLabel.where(_.$fieldName == this.id)
                 |
                 |  (Phase 6 will replace the scan with an O(1) inverse-index lookup; the body
                 |   stays semantically the same.)
                 |""".stripMargin
            )
        else
          // Ambiguous — multiple fields of the same S point at T. Each needs its own explicit
          // back-ref accessor on T, named `<field-sans-Id><S>s`. Mirror the 1-ref branch's escape
          // hatch (`declaredMethod`): report only the accessors still MISSING, so once the user
          // declares them the lint clears. The old code called `errorAndAbort` unconditionally —
          // it kept firing even after the suggested accessors were declared, sending agents in
          // circles (the error suggested a fix that never worked).
          def accessorNameFor(fname: String): String =
            s"${fname.stripSuffix("Id").stripSuffix("Ids")}${sSym.name}s"
          val missing = hits.filter { case (_, _, fname) =>
            tSym.declaredMethod(accessorNameFor(fname)).isEmpty
          }
          if missing.nonEmpty then
            val fieldList = missing.map(_._3).mkString(", ")
            val suggestions = missing
              .map { case (_, _, fname) =>
                s"    def ${accessorNameFor(fname)}(using db: Db): List[${sSym.name}] =\n" +
                  s"      db.$sLabel.where(_.$fname == this.id)"
              }
              .mkString("\n")
            report.errorAndAbort(
              s"""Schema.entitiesOf: ${tSym.name} is referenced from ${sSym.name} via multiple
                 |  fields ($fieldList). The auto-derived back-ref accessor '$sLabel' is ambiguous,
                 |  so ${tSym.name} must declare one explicit back-ref accessor per field, using the
                 |  exact names below (the lint matches these names, so declaring them clears it):
                 |
                 |$suggestions
                 |""".stripMargin
            )
      }
    }

  /** Every `RefTo[X]` (also `Option[RefTo[X]]` and `List[RefTo[X]]`) on a schema entity implies `X`
    * must itself be in the schema — otherwise the runtime can't resolve the ref, the writer's
    * RefNotFound check has no target to validate against, and `db.<label>` lookups by ref silently
    * miss. Today the gap surfaces as `UNKNOWN_ENTITY` at the first command that emits a ref to the
    * missing entity, far from the cause. Surfacing it at `Schema.entitiesOf[S]` ties the error to
    * the actual omission with an actionable suggestion.
    *
    * Self-references (`X.id: RefTo[X]`) are excluded — `X` itself is in the schema by construction.
    */
  private def validateSchemaReachability(using
      q: Quotes
  )(
      labels: List[String],
      elemTypes: List[q.reflect.TypeRepr]
  ): Unit =
    import q.reflect.*
    val refToSym = TypeRepr.of[RefTo[Any]].typeSymbol
    val optSym = TypeRepr.of[Option[Any]].typeSymbol
    val listSym = TypeRepr.of[List[Any]].typeSymbol

    val schemaSyms: Set[Symbol] = elemTypes.map(_.typeSymbol).toSet

    def refTarget(ftype: TypeRepr): Option[TypeRepr] =
      ftype.dealias match
        case AppliedType(ctor, List(arg)) if ctor.typeSymbol == refToSym =>
          Some(arg)
        case AppliedType(ctor, List(inner))
            if ctor.typeSymbol == optSym || ctor.typeSymbol == listSym =>
          inner.dealias match
            case AppliedType(refCtor, List(arg)) if refCtor.typeSymbol == refToSym =>
              Some(arg)
            case _ => None
        case _ => None

    val schemaSnippet: String =
      val pairs = labels.zip(elemTypes).map { case (l, t) => s"$l: ${t.typeSymbol.name}" }
      s"type Schema = (${pairs.mkString(", ")})"

    elemTypes.foreach { sType =>
      val sSym = sType.typeSymbol
      sSym.caseFields.foreach { f =>
        // Self-id (`x.id: RefTo[X]`) always points at `X`, which is by definition in the schema.
        // `validateBackRefAccessors` already excludes it; do the same here.
        if f.name == "id" then ()
        else
          refTarget(sType.memberType(f)).foreach { target =>
            val targetSym = target.typeSymbol
            // Runtime registers system entities apart from the Schema.
            val systemTarget = MarcelEntityMacro.isFrameworkSystemEntity(targetSym)
            if !schemaSyms.contains(targetSym) && !systemTarget then
              val proposedLabel = lowercaseFirst(targetSym.name) + "s"
              report.errorAndAbort(
                s"""Schema.entitiesOf: ${sSym.name} has field '${f.name}: ${sType
                    .memberType(f)
                    .show}', but ${targetSym.name} is not declared in the Schema. Every RefTo
                   |  target must be a member of the Schema so the runtime can resolve and
                   |  validate references.
                   |
                   |  Add ${targetSym.name} to the Schema, e.g.:
                   |    $schemaSnippet  // current
                   |    type Schema = (${(labels
                    .zip(elemTypes)
                    .map { case (l, t) =>
                      s"$l: ${t.typeSymbol.name}"
                    } :+ s"$proposedLabel: ${targetSym.name}")
                    .mkString(", ")})  // with ${targetSym.name}
                   |
                   |  (Pick whichever label reads naturally; the proposal is just a default.)
                   |""".stripMargin
              )
          }
      }
    }

  private def lowercaseFirst(s: String): String =
    if s.isEmpty then s else s.head.toLower.toString + s.tail

  /** The entity types a schema declares, in declaration order. Shared with the copy manifest's
    * completeness macro, which asks the same question of the same schema ("which enums does this
    * app store?") and must not re-derive the answer from its own idea of what a schema is.
    */
  private[marcel] def schemaElementTypes[S: Type](using
      q: Quotes
  ): List[q.reflect.TypeRepr] =
    import q.reflect.*
    Implicits.search(TypeRepr.of[Mirror.ProductOf[S]]) match
      case success: ImplicitSearchSuccess =>
        readTypeTuple(TypeSelect(success.tree, "MirroredElemTypes").tpe)
      case _: ImplicitSearchFailure =>
        report.errorAndAbort(
          s"${TypeRepr.of[S].show} is not a schema — declare it as a named tuple, " +
            "e.g. `type Schema = (items: Item, users: User)`."
        )

  private def readTypeTuple(using q: Quotes)(tpe: q.reflect.TypeRepr): List[q.reflect.TypeRepr] =
    import q.reflect.*
    tpe.dealias match
      case AppliedType(_, List(head, tail)) =>
        head :: readTypeTuple(tail)
      case other =>
        if other =:= TypeRepr.of[EmptyTuple] then Nil
        else
          report.errorAndAbort(
            s"expected tuple of types, got: ${other.show}"
          )

  private def readStringTuple(using q: Quotes)(tpe: q.reflect.TypeRepr): List[String] =
    import q.reflect.*
    tpe.dealias match
      case AppliedType(_, List(head, tail)) =>
        val s = head.dealias match
          case ConstantType(StringConstant(v)) => v
          case other =>
            report.errorAndAbort(s"expected singleton string label, got: ${other.show}")
        s :: readStringTuple(tail)
      case other =>
        if other =:= TypeRepr.of[EmptyTuple] then Nil
        else
          report.errorAndAbort(
            s"expected tuple of string labels, got: ${other.show}"
          )
