package marcel.macros

import marcel.codec.MarcelCodec
import marcel.core.{
  Entity,
  EntityDef,
  EntityName,
  EnumName,
  FieldDef,
  FrameworkFieldNames,
  NumberKind,
  OnDeleteRule,
  RefTo,
  UniqueKey
}
import marcel.entity.{
  MarcelEntity,
  StoredFileRef,
  User,
  ephemeral,
  onDelete,
  ownedBy,
  systemEntity,
  unbounded,
  uniqueKeys,
  uniqueKeysNormalized
}
import marcel.forms.{FieldConstraint, MarcelPrimitive, MarcelValidator}
import marcel.rules.{EntityWorkflow, Transitions, WorkflowDef}
import marcel.values.{DateInterval, DateTimeInterval, IntervalEnd, MonthInterval, TimeOfDayInterval}

import java.time.{Instant, LocalDate}
import scala.quoted.*

/** Macro implementation for `derives MarcelEntity`.
  *
  * Required framework fields (compile error if missing):
  *   - `id: RefTo[Self]` — entity's own id, minted by the runtime at create
  *   - `createdAt: Instant` — timestamp at create
  *   - `updatedAt: Instant` — timestamp at last write (create or field update)
  */
object MarcelEntityMacro:

  /** Whether a field type is a STRING-shaped enum: a Scala 3 `enum` (or a sealed hierarchy) whose
    * every case is a parameterless singleton. That is exactly the shape `FieldDef.Enum` models and
    * `EnumCodec` encodes, and it is the same question the copy manifest asks when it demands an
    * `EnumCopy` for every enum the schema stores — so both ask it here rather than each carrying
    * its own idea of what an enum field is.
    */
  private[marcel] def isStringEnumType(using q: Quotes)(tpe: q.reflect.TypeRepr): Boolean =
    import q.reflect.*
    val symbol = tpe.typeSymbol
    val isSealed =
      symbol.flags.is(Flags.Enum) || (symbol.children.nonEmpty && symbol.flags.is(Flags.Sealed))
    isSealed && symbol.children.nonEmpty && symbol.children.forall(_.caseFields.isEmpty)

  def deriveImpl[A: Type](using q: Quotes): Expr[MarcelEntity[A]] =
    import q.reflect.*

    val tpe = TypeRepr.of[A]
    val sym = tpe.typeSymbol

    if !sym.flags.is(Flags.Case) then
      report.errorAndAbort(
        s"derives MarcelEntity requires a case class, got: ${sym.name}"
      )

    val entityNameStr = lowercaseFirst(sym.name)

    val frameworkFieldExpr = validateFrameworkFields(tpe)

    val caseFieldNames: Set[String] = sym.caseFields.map(_.name).toSet
    val onDeletePolicies: Map[String, OnDeleteRule] =
      collectOnDeletePolicies(sym, caseFieldNames, entityNameStr)
    val ownershipField: Option[String] = collectOwnedBy(tpe, sym, entityNameStr)

    // Third element: does the field map to FieldDef.Json? Tracked meta-level so the
    // @uniqueKeys validation below can reject Json-backed key fields at compile time.
    val fieldPairs: List[
      (Expr[(String, FieldDef)], Option[Expr[(String, List[FieldConstraint])]], Boolean)
    ] =
      sym.caseFields.map { f =>
        val fname = f.name
        val ftype = tpe.memberType(f)
        val (innerType, isOption) = unwrapOption(ftype)
        val explicitPolicy: Option[OnDeleteRule] = onDeletePolicies.get(fname)
        val (fdExpr, isJson) =
          mapTypeToFieldDef(
            innerType,
            !isOption,
            fname,
            isOption,
            explicitPolicy,
            entityNameStr,
            NestedRefFields.contains(sym.fullName -> fname)
          )
        val constraintsExpr = primitiveConstraints(innerType).map { cs =>
          '{ (${ Expr(fname) }, $cs) }
        }
        ('{ (${ Expr(fname) }, $fdExpr) }, constraintsExpr, isJson)
      }

    // Forward-accessor lint runs AFTER `mapTypeToFieldDef`, so type-level rejections (suffix
    // missing, List[RefTo] unsupported) surface first with their specific guidance. This pass
    // only fires for fields whose shape is already valid — every `xId: RefTo[X]` (or Option)
    // must have a matching `def x(using Db): Option[X]` method on the case class.
    validateRefAccessors(tpe)

    // Structural-trait checks run LAST so the specific per-field errors above always fire first
    // (the existing `typeCheckErrors` tests assert their exact messages). Order matters: with
    // errorAndAbort, only the first error per macro expansion is emitted, so structural checks
    // here would mask the more actionable field-level guidance if placed earlier.
    validateExtendsEntity(tpe)
    validateReservedNames(sym)

    // Reject `derives Codec.AsObject, MarcelEntity` on an entity carrying any `Instant` field —
    // the codec compiles but the entity fails `EntitySchemaCheck` at boot because circe's default
    // `Encoder[Instant]` produces ISO-8601 strings while `FieldDef.DateTime` expects a JSON
    // number. `derives MarcelCodec` injects the right codec at derivation time; this check makes
    // the legacy pattern fail fast at compile rather than after boot.
    validateMarcelCodecForInstant(tpe, entityNameStr)

    val mapExpr: Expr[Map[String, FieldDef]] =
      '{ Map(${ Varargs(fieldPairs.map(_._1)) }*) }

    val fieldConstraintsExpr: Expr[Map[String, List[FieldConstraint]]] =
      '{ Map(${ Varargs(fieldPairs.flatMap(_._2)) }*) }

    val jsonFieldNames: Set[String] = sym.caseFields
      .zip(fieldPairs)
      .collect { case (f, (_, _, true)) => f.name }
      .toSet

    val uniquenessExpr: Expr[List[UniqueKey]] =
      buildUniquenessExpr(sym, caseFieldNames, jsonFieldNames, entityNameStr)

    val systemFlagExpr: Expr[Boolean] = Expr(hasSystemAnnotation(sym))

    val unboundedFlag: Boolean = hasUnboundedAnnotation(sym)
    if unboundedFlag && hasSystemAnnotation(sym) then
      report.errorAndAbort(
        s"@unbounded on $entityNameStr conflicts with @systemEntity — system rows never reach " +
          "clients, so there is nothing to load partially. Drop one of the annotations."
      )

    val ephemeralFlag: Boolean = hasEphemeralAnnotation(sym)
    if ephemeralFlag && hasSystemAnnotation(sym) then
      report.errorAndAbort(
        s"@ephemeral on $entityNameStr conflicts with @systemEntity — system entities are " +
          "framework-owned durable rows (User, MigrationRecord, …). Drop one of the annotations."
      )
    // Compile-time ref-ban: a durable entity may not hold a RefTo to an ephemeral one (it would
    // dangle after the ephemeral row vanishes on restart). Runs after `mapTypeToFieldDef` so the
    // field shapes are already known-valid; only fires for well-formed RefTo fields.
    validateEphemeralRefs(tpe, ephemeralFlag, entityNameStr)

    val validatorExpr: Expr[MarcelValidator[A]] = resolveValidator[A](tpe)

    // Companion-declared lifecycle state machine (`given workflow: Transitions[A, Status]`).
    // Summoned like the validator; compiled into EntityDef both as the string-level WorkflowDef
    // (writer enforcement) and the typed state machine (opt-in transition specs + UI affordances).
    val workflowSummon = Expr.summon[EntityWorkflow[A]]
    val workflowExpr: Expr[Option[WorkflowDef]] =
      workflowSummon match
        case Some(wf) => '{ Some($wf.workflowDef) }
        case None => '{ None }
    val transitionsTypedExpr: Expr[Option[Transitions[A, ?]]] =
      workflowSummon match
        case Some(wf) => '{ Some($wf.typed) }
        case None => '{ None }

    val decoderExpr = Expr
      .summon[io.circe.Decoder[A]]
      .getOrElse(
        report.errorAndAbort(
          s"derives MarcelEntity needs an io.circe.Decoder[${tpe.show}] in scope. " +
            s"Add `derives MarcelCodec` to the case class (NOT `Codec.AsObject` — that path " +
            s"has a known footgun with `Instant` fields: circe's default codec produces ISO-8601 " +
            s"strings while `FieldDef.DateTime` expects JSON numbers, and the entity passes " +
            s"compile but fails `EntitySchemaCheck` at boot)."
        )
      )
    val encoderExpr = Expr
      .summon[io.circe.Encoder[A]]
      .getOrElse(
        report.errorAndAbort(
          s"derives MarcelEntity needs an io.circe.Encoder[${tpe.show}] in scope. " +
            s"Add `derives MarcelCodec` to the case class (see Decoder error above for why " +
            s"not `Codec.AsObject`)."
        )
      )

    // `entityDef` is LAZY on purpose: the summoned validator/workflow givens usually live on the
    // entity's companion, and `MarcelEntityCompanion`'s constructor materializes this instance
    // while that companion is still initializing. An eager val would read those members as null;
    // lazy defers evaluation to first real use, by which point the companion is fully built.
    '{
      new MarcelEntity[A]:
        self =>
        lazy val entityDef: EntityDef[A] = EntityDef[A](
          name = EntityName(${ Expr(entityNameStr) }),
          fields = $mapExpr,
          frameworkFields = Some($frameworkFieldExpr),
          uniqueness = $uniquenessExpr,
          fieldConstraints = $fieldConstraintsExpr,
          system = $systemFlagExpr,
          validator = $validatorExpr,
          workflow = $workflowExpr,
          transitionsTyped = $transitionsTypedExpr,
          ownership = ${ Expr(ownershipField) },
          unbounded = ${ Expr(unboundedFlag) },
          ephemeral = ${ Expr(ephemeralFlag) },
          definedIn = Some(self.getClass)
        )(using $decoderExpr, $encoderExpr)
    }

  /** Resolve the entity's custom `MarcelValidator[A]`, or fall back to the no-op validator.
    *
    * Custom validators are declared as `given MarcelValidator[A]`, conventionally in the entity's
    * companion object. Most entities have none — that stays zero-ceremony: the summon resolves the
    * global no-op `MarcelValidator.default`, the EntityDef gets the no-op, no warning.
    *
    * The failure mode this guards against: the author writes a validator but it does not win the
    * implicit search at the derivation site — a plain `val`/`def`/`object` instead of a `given`, or
    * a given the search cannot resolve (out of scope, ambiguity, unsatisfied using params). The
    * validator would then be silently replaced by the no-op on BOTH enforcement paths (writer-side
    * `EntityDef.validator` and Scala.js form validation). So whenever the summon did NOT produce a
    * custom validator, scan the entity's companion object and its enclosing class/object for any
    * term member whose type conforms to `MarcelValidator[A]` — parameterless, or a conditional
    * given whose using-params the search could not satisfy — and fail compilation with a
    * copy-pasteable fix.
    */
  private def resolveValidator[A: Type](using
      q: Quotes
  )(entityTpe: q.reflect.TypeRepr): Expr[MarcelValidator[A]] =
    import q.reflect.*

    // The global no-op given (`MarcelValidator.default`) makes the summon always succeed; a
    // custom given wins over it by specificity. Identify "no custom validator" by checking
    // whether the summoned term bottoms out in that method's symbol.
    val defaultGivenSym =
      TypeRepr.of[MarcelValidator.type].typeSymbol.declaredMethod("default").headOption
    def isFrameworkDefault(term: Term): Boolean = term match
      case TypeApply(fn, _) => isFrameworkDefault(fn)
      case Apply(fn, _) => isFrameworkDefault(fn)
      case Inlined(_, _, inner) => isFrameworkDefault(inner)
      case other => defaultGivenSym.contains(other.symbol)

    Expr.summon[MarcelValidator[A]] match
      case Some(custom) if !isFrameworkDefault(custom.asTerm) => custom
      case _ =>
        val sym = entityTpe.typeSymbol
        findOrphanValidator(entityTpe).foreach { (scope, member) =>
          val companionClass =
            if sym.companionModule.exists then sym.companionModule.moduleClass
            else Symbol.noSymbol
          val where =
            if scope == companionClass then s"object ${sym.name}"
            else scope.name.stripSuffix("$")
          // Context params of a conditional given (`given v(using X, Y): MarcelValidator[A]`).
          // Non-empty here means the summon failed BECAUSE those params were unsatisfiable.
          def contextParams(t: TypeRepr): List[TypeRepr] = t match
            case mt: MethodType => mt.paramTypes ++ contextParams(mt.resType)
            case bt: ByNameType => contextParams(bt.underlying)
            case _ => Nil
          val unsatisfiedContext =
            if member.flags.is(Flags.Given) then contextParams(scope.typeRef.memberType(member))
            else Nil
          val (problem, fix) =
            if unsatisfiedContext.nonEmpty then
              (
                s"its context parameters (using " +
                  s"${unsatisfiedContext.map(_.show).mkString(", ")}) could not be satisfied " +
                  s"at the derivation site, so the given is not summonable",
                s"Fix: make those givens resolvable where ${sym.name} is derived (companion " +
                  s"objects of the parameter types are the most reliable spot), or remove the " +
                  s"using clause if the validator does not actually need them."
              )
            else
              val p =
                if member.flags.is(Flags.Given) then
                  s"it is declared as a given but the implicit search cannot resolve it at " +
                    s"the derivation site (ambiguous with another given, or it has unsatisfied " +
                    s"using parameters)"
                else s"it is a plain ${if member.isDefDef then "def" else "val"}, not a `given`"
              (
                p,
                s"Fix: declare it as a given in ${sym.name}'s companion object:\n\n" +
                  s"  object ${sym.name}:\n" +
                  s"    given MarcelValidator[${sym.name}] = ..."
              )
          report.errorAndAbort(
            s"derives MarcelEntity: ${sym.name} has a MarcelValidator[${sym.name}] declared at " +
              s"'$where.${member.name}', but $problem. The framework would silently fall back " +
              s"to the no-op validator and the custom validation would NEVER run — neither in " +
              s"the writer (EntityDef.validator) nor in Scala.js form validation.\n\n" +
              s"$fix\n\n" +
              s"(Entities without any MarcelValidator declaration are fine — they intentionally " +
              s"get the no-op validator.)"
          )
        }
        '{ MarcelValidator.none[A] }

  /** Scan the entity's companion object and enclosing class/object (not packages) for a term member
    * typed `<:< MarcelValidator[A]` that is either parameterless or a conditional given
    * (using-params only). Returns `(scope, member)` for the first hit. Only called after
    * `Expr.summon[MarcelValidator[A]]` failed, so any hit is a declaration the author wrote that
    * the framework cannot see — for a conditional given that means its context parameters were
    * unsatisfiable at the derivation site.
    */
  private def findOrphanValidator[A: Type](using
      q: Quotes
  )(entityTpe: q.reflect.TypeRepr): Option[(q.reflect.Symbol, q.reflect.Symbol)] =
    import q.reflect.*
    val sym = entityTpe.typeSymbol
    val validatorTpe = TypeRepr.of[MarcelValidator].appliedTo(entityTpe)

    // Only parameterless members can hold "the" validator instance — with one exception: a
    // `given` def with using-params (conditional given). Given defs only take using clauses,
    // so if one returning MarcelValidator[A] exists here while the summon bottomed out at the
    // default, its context is unsatisfiable at the derivation site and it would be silently
    // skipped. Non-given methods with params and type-parametric defs stay excluded to avoid
    // false positives on helpers/factories.
    def resultType(isGiven: Boolean)(t: TypeRepr): Option[TypeRepr] = t match
      case mt: MethodType if mt.paramNames.isEmpty || isGiven => resultType(isGiven)(mt.resType)
      case _: MethodType => None
      case _: PolyType => None
      case bt: ByNameType => resultType(isGiven)(bt.underlying)
      case other => Some(other)

    def isOrphan(scope: Symbol)(member: Symbol): Boolean =
      member.isTerm && !member.flags.is(Flags.Synthetic) &&
        resultType(member.flags.is(Flags.Given))(scope.typeRef.memberType(member))
          .exists(_ <:< validatorTpe)

    def scan(scope: Symbol): Option[(Symbol, Symbol)] =
      if !scope.exists || !scope.isClassDef then None
      else scope.declarations.find(isOrphan(scope)).map(m => (scope, m))

    val companionScope =
      if sym.companionModule.exists then sym.companionModule.moduleClass else Symbol.noSymbol
    val ownerScope =
      val o = sym.owner
      if o.exists && !o.isPackageDef && o.isClassDef then o else Symbol.noSymbol

    scan(companionScope).orElse(scan(ownerScope))

  private[macros] val frameworkFieldNames: Set[String] = Set("id", "createdAt", "updatedAt")

  /** Find and validate the three framework fields on the case class. Returns an Expr building the
    * `FrameworkFieldNames` value with the names from this specific case class.
    *
    * Convention: the names default to `id`, `createdAt`, `updatedAt`. Future relaxation (let users
    * rename) would extend this to scan all fields for matching types — for now we require exactly
    * these names, with the right types. Compile error otherwise.
    */
  private def validateFrameworkFields[A: Type](using
      q: Quotes
  )(entityTpe: q.reflect.TypeRepr): Expr[FrameworkFieldNames] =
    import q.reflect.*

    val sym = entityTpe.typeSymbol
    val caseFieldsByName: Map[String, q.reflect.Symbol] =
      sym.caseFields.map(f => f.name -> f).toMap
    val entityName = sym.name

    def requireField(name: String, expectedType: TypeRepr, hint: String): Unit =
      caseFieldsByName.get(name) match
        case None =>
          report.errorAndAbort(
            s"derives MarcelEntity: case class $entityName must declare a `$name` field ($hint). " +
              s"Add it as: `$name: ${expectedType.show}`."
          )
        case Some(f) =>
          val ftype = entityTpe.memberType(f)
          if !(ftype =:= expectedType) then
            report.errorAndAbort(
              s"derives MarcelEntity: $entityName.$name must be of type ${expectedType.show}, " +
                s"got ${ftype.show}. Declare it as `$name: ${expectedType.show}`."
            )

    // id: RefTo[Self] — phantom-typed self-reference. Compile-time guarantee that every
    // existing entity points back at its own type.
    val refToSelfTpe: TypeRepr = TypeRepr.of[RefTo].appliedTo(entityTpe)
    requireField("id", refToSelfTpe, "ref minted at create time, immutable thereafter")

    val instantTpe: TypeRepr = TypeRepr.of[Instant]
    requireField("createdAt", instantTpe, "set on create, frozen thereafter")
    requireField("updatedAt", instantTpe, "bumped on every write")

    '{
      FrameworkFieldNames(
        id = "id",
        createdAt = "createdAt",
        updatedAt = "updatedAt"
      )
    }

  /** Require the case class to `extends Entity[Self]`. The trait carries `def id: RefTo[Self]`,
    * which is structurally satisfied by every `derives MarcelEntity` entity's mandatory `id` field.
    * Adding the marker lets framework code reach `entity.id` generically without going through the
    * `MarcelEntity` typeclass, and enables the in-place extension methods
    * `entity.update(_.copy(...))` and `entity.delete` defined on `Entity[Self]`.
    */
  private def validateExtendsEntity[A: Type](using
      q: Quotes
  )(entityTpe: q.reflect.TypeRepr): Unit =
    import q.reflect.*
    val sym = entityTpe.typeSymbol
    val entityTraitTpe = TypeRepr.of[Entity].appliedTo(entityTpe)
    if !(entityTpe <:< entityTraitTpe) then
      report.errorAndAbort(
        s"derives MarcelEntity: case class ${sym.name} must extend Entity[${sym.name}]. " +
          s"Add the marker so the framework's in-place extensions (`entity.update(_.copy(...))`, " +
          s"`entity.delete`) are in scope:\n\n" +
          s"  case class ${sym.name}(...)\n" +
          s"      extends Entity[${sym.name}]\n" +
          s"      derives MarcelCodec, MarcelEntity\n"
      )

  /** If the entity declares any `java.time.Instant` field (required or optional), require the case
    * class to also `derives MarcelCodec` (which puts a `MarcelCodec[A] <: Codec.AsObject[A]` given
    * in the companion). The legacy `derives Codec.AsObject` would satisfy the Encoder/Decoder
    * summons above (and so the rest of the macro would succeed), but circe's default
    * `Encoder[Instant]` produces ISO-8601 strings, which mismatches `FieldDef.DateTime`'s
    * JSON-number contract — the entity then fails `EntitySchemaCheck` at boot.
    *
    * Catching this at compile time is the whole point of the `MarcelCodec` derive; the macro emits
    * a copy-pasteable error pointing at the right fix.
    */
  private def validateMarcelCodecForInstant[A: Type](using
      q: Quotes
  )(entityTpe: q.reflect.TypeRepr, entityName: String): Unit =
    import q.reflect.*
    val sym = entityTpe.typeSymbol
    val instantTpe = TypeRepr.of[Instant]
    val instantFields: List[String] = sym.caseFields.flatMap { f =>
      val ftype = entityTpe.memberType(f)
      val (innerType, _) = unwrapOption(ftype)
      if innerType.dealias =:= instantTpe then Some(f.name) else None
    }
    if instantFields.isEmpty then return
    // `MarcelCodec[A]` is a subtype of `Codec.AsObject[A]`; the legacy derive only places a
    // plain `Codec.AsObject[A]` given. Summon the stricter type — present iff `derives
    // MarcelCodec` is on the case class.
    val marcelCodecApplied = TypeRepr.of[MarcelCodec].appliedTo(entityTpe)
    marcelCodecApplied.asType match
      case '[t] =>
        if Expr.summon[t].isEmpty then
          val fieldList =
            instantFields.map(n => s"`$n: Instant`").mkString(", ")
          report.errorAndAbort(
            s"derives MarcelEntity: entity ${sym.name} declares Instant field(s) ($fieldList) " +
              s"but no `given MarcelCodec[${sym.name}]` in scope. The legacy `derives " +
              s"Codec.AsObject` compiles silently here but produces ISO-8601 strings for " +
              s"`Instant`, mismatching `FieldDef.DateTime` (JSON number) and crashing " +
              s"$entityName at boot via `EntitySchemaCheck`.\n\n" +
              s"Fix: replace `derives Codec.AsObject, MarcelEntity` with `derives MarcelCodec, " +
              s"MarcelEntity` on ${sym.name}. `MarcelCodec` injects the framework's " +
              s"`Encoder[Instant]` / `Decoder[Instant]` (epoch millis) at derivation time."
          )

  /** Names the framework reserves on every `Entity[Self]`: `update` (runtime-diff patch) and
    * `delete` (sugar for `EventDraft.deleteEntity`). A case class declaring its own method with
    * either name would shadow the extension — silently in some call positions, confusingly in
    * others. Fail at compile time with a rename hint.
    */
  private def validateReservedNames(using
      q: Quotes
  )(sym: q.reflect.Symbol): Unit =
    import q.reflect.*
    val ReservedExtensions = Set("update", "delete")
    ReservedExtensions.foreach { reserved =>
      if sym.declaredMethod(reserved).nonEmpty then
        report.errorAndAbort(
          s"derives MarcelEntity: case class ${sym.name} declares a method '$reserved' " +
            s"which collides with the framework's extension method on Entity[${sym.name}]. " +
            s"Rename to '${reserved}Xxx' (e.g. '${reserved}Status', '${reserved}AndArchive')."
        )
    }

  /** For every case field whose type is `RefTo[X]` or `Option[RefTo[X]]`, verify the case class
    * declares a method named `<field-without-Id>` to resolve the ref. Compile error otherwise with
    * a copy-paste-ready suggestion. The framework's `.resolve` extension keeps the body to one
    * line; the convention here just enforces that every ref has its resolver visible in source.
    *
    * Self-id (`id: RefTo[Self]`) is exempt — it's the storage of the entity's own ref, no `xId/x`
    * split applies.
    *
    * Suffix correctness (`xId` / `xIds` ending) is checked separately in `mapTypeToFieldDef`; this
    * pass assumes the field name is well-formed and skips fields that aren't.
    */
  private def validateRefAccessors[A: Type](using
      q: Quotes
  )(entityTpe: q.reflect.TypeRepr): Unit =
    import q.reflect.*
    val sym = entityTpe.typeSymbol
    val refToSym = TypeRepr.of[RefTo[Any]].typeSymbol
    val listSym = TypeRepr.of[List[Any]].typeSymbol

    sym.caseFields.foreach { f =>
      if f.name == "id" then ()
      else
        val ftype = entityTpe.memberType(f)
        val (innerType, _) = unwrapOption(ftype)

        innerType.dealias match
          // Singular: RefTo[X] or Option[RefTo[X]] — both resolve to Option[X] via .resolve.
          case AppliedType(ctor, List(target)) if ctor.typeSymbol == refToSym =>
            if f.name.endsWith("Id") then
              val accessorName = f.name.stripSuffix("Id")
              if sym.declaredMethod(accessorName).isEmpty then
                val targetName = target.typeSymbol.name
                report.errorAndAbort(
                  s"""derives MarcelEntity: ${sym.name} has ref field '${f.name}: ${ftype.show}'
                     |  but no resolved accessor '$accessorName' is declared. Every RefTo field
                     |  needs a 1-line resolver — the framework enforces the convention rather
                     |  than auto-generating, so the body is readable when debugging.
                     |
                     |  Add to ${sym.name}:
                     |    def $accessorName(using db: Db): Option[$targetName] = ${f.name}.resolve
                     |
                     |  (`Db` is the per-app alias for `TypedDb[Schema]` in shared/Entities.scala.)
                     |""".stripMargin
                )

          // Plural: List[RefTo[X]] — accessor name strips `Ids`, resolves to List[X].
          case AppliedType(ctor, List(elem)) if ctor.typeSymbol == listSym =>
            elem.dealias match
              case AppliedType(refCtor, List(target)) if refCtor.typeSymbol == refToSym =>
                if f.name.endsWith("Ids") then
                  val accessorName = f.name.stripSuffix("Ids") + "s"
                  if sym.declaredMethod(accessorName).isEmpty then
                    val targetName = target.typeSymbol.name
                    report.errorAndAbort(
                      s"""derives MarcelEntity: ${sym.name} has list-ref field '${f.name}: ${ftype.show}'
                         |  but no resolved accessor '$accessorName' is declared.
                         |
                         |  Add to ${sym.name}:
                         |    def $accessorName(using db: Db): List[$targetName] = ${f.name}.resolve
                         |""".stripMargin
                    )
              case _ => ()

          case _ => ()
    }

  private def lowercaseFirst(s: String): String =
    if s.isEmpty then s else s.head.toLower.toString + s.tail

  private def unwrapOption(using
      q: Quotes
  )(
      tpe: q.reflect.TypeRepr
  ): (q.reflect.TypeRepr, Boolean) =
    import q.reflect.*
    if tpe <:< TypeRepr.of[Option[Any]] then
      tpe.dealias match
        case AppliedType(_, List(inner)) => (inner, true)
        case _ => (tpe, false)
    else (tpe, false)

  // Best effort: path-dependent children and F-bounded generics escape the walk.
  private def findNested(using
      q: Quotes
  )(
      root: q.reflect.TypeRepr
  )(
      isHit: q.reflect.TypeRepr => Boolean
  ): Option[(String, q.reflect.TypeRepr)] =
    import q.reflect.*
    val seen = scala.collection.mutable.Set.empty[String]

    def loop(tpe: TypeRepr, path: List[String]): Option[(String, TypeRepr)] =
      val t = tpe.dealias
      val key = t.show
      if seen.contains(key) then None
      else
        seen += key
        if isHit(t) then Some((renderPath(path), t))
        else
          t match
            case AppliedType(_, args) =>
              args.iterator
                .map(a => loop(a, path))
                .collectFirst { case Some(hit) => hit }
                .orElse(structure(t, path))
            case _ =>
              structure(t, path)

    def structure(t: TypeRepr, path: List[String]): Option[(String, TypeRepr)] =
      val s = t.typeSymbol
      if s.flags.is(Flags.Case) && s.caseFields.nonEmpty then
        s.caseFields.iterator
          .map(f => loop(t.memberType(f), path :+ f.name))
          .collectFirst { case Some(hit) => hit }
      else if (s.flags.is(Flags.Sealed) || s.flags.is(Flags.Enum)) && s.children.nonEmpty then
        // Child case-class types are reached via their TypeRef. Best-effort: parameterized
        // children leave their type params unsubstituted, so refs hidden behind a child's type
        // param escape the walk (the agent's sum-type payloads are monomorphic in practice).
        s.children.iterator
          .filter(_.isClassDef)
          .map(child => loop(child.typeRef, path :+ child.name))
          .collectFirst { case Some(hit) => hit }
      else None

    def renderPath(path: List[String]): String =
      if path.isEmpty then "(root)" else path.mkString(".")

    loop(root, Nil)

  /** Returns the synthesized `FieldDef` expression plus a meta-level flag: `true` when the field
    * fell through to the `FieldDef.Json` escape hatch. The flag feeds the `@uniqueKeys` validation,
    * which rejects Json-backed key fields at compile time.
    */
  private def mapTypeToFieldDef(using
      q: Quotes
  )(
      tpe: q.reflect.TypeRepr,
      required: Boolean,
      fieldName: String,
      isOption: Boolean,
      explicitOnDelete: Option[OnDeleteRule],
      entityName: String,
      canNestRefs: Boolean
  ): (Expr[FieldDef], Boolean) =
    import q.reflect.*
    val req = Expr(required)

    // Reject `@onDelete` on non-ref fields early so the error mentions the annotation directly.
    // The type-level branches below would otherwise reject the field for a different reason
    // (or succeed silently for a non-ref type), masking the user-facing mistake.
    val refToCtorSym = TypeRepr.of[RefTo[Any]].typeSymbol
    val isRefField = tpe.dealias match
      case AppliedType(ctor, _) if ctor.typeSymbol == refToCtorSym => true
      case _ => false
    if explicitOnDelete.isDefined && !isRefField then
      report.errorAndAbort(
        s"@onDelete on $entityName.$fieldName: field must be RefTo[X] or Option[RefTo[X]], " +
          s"got ${tpe.show}."
      )

    primitiveFieldDef(tpe, req).map(fd => (fd, false)).getOrElse {
      if tpe =:= TypeRepr.of[String] then
        ('{ FieldDef.Str(required = $req, default = None) }, false)
      else if tpe =:= TypeRepr.of[Int] || tpe =:= TypeRepr.of[Long] then
        ('{ FieldDef.Num(required = $req, kind = NumberKind.Integer, default = None) }, false)
      else if tpe =:= TypeRepr.of[Double] then
        ('{ FieldDef.Num(required = $req, kind = NumberKind.Decimal, default = None) }, false)
      else if tpe =:= TypeRepr.of[Boolean] then
        ('{ FieldDef.Bool(required = $req, default = None) }, false)
      else if tpe =:= TypeRepr.of[LocalDate] then
        ('{ FieldDef.DateOnly(required = $req, default = None) }, false)
      else if tpe =:= TypeRepr.of[Instant] then
        ('{ FieldDef.DateTime(required = $req, default = None) }, false)
      else if tpe =:= TypeRepr.of[DateTimeInterval] then
        ('{ FieldDef.DateTimeInterval(required = $req, default = None) }, false)
      else if tpe =:= TypeRepr.of[DateInterval.Inclusive] then
        ('{ FieldDef.DateInterval($req, IntervalEnd.Inclusive) }, false)
      else if tpe =:= TypeRepr.of[DateInterval.Exclusive] then
        ('{ FieldDef.DateInterval($req, IntervalEnd.Exclusive) }, false)
      else if tpe =:= TypeRepr.of[MonthInterval.Inclusive] then
        ('{ FieldDef.MonthInterval($req, IntervalEnd.Inclusive) }, false)
      else if tpe =:= TypeRepr.of[MonthInterval.Exclusive] then
        ('{ FieldDef.MonthInterval($req, IntervalEnd.Exclusive) }, false)
      else if tpe =:= TypeRepr.of[DateInterval] || tpe =:= TypeRepr.of[MonthInterval] then
        val interval = tpe.typeSymbol.name
        report.errorAndAbort(
          s"derives MarcelEntity: field '$fieldName: $interval' must say which end a person " +
            s"names: $interval.Inclusive for the last one, or $interval.Exclusive for the one " +
            "the interval ends on."
        )
      else if tpe =:= TypeRepr.of[TimeOfDayInterval] then
        ('{ FieldDef.TimeOfDayInterval(required = $req, default = None) }, false)
      else
        // Try RefTo[E]: opaque type appears in client code as RefTo[E] (not as String).
        val refToSym = TypeRepr.of[RefTo[Any]].typeSymbol
        val listSym = TypeRepr.of[List[Any]].typeSymbol
        tpe.dealias match
          case AppliedType(ctor, List(target)) if ctor.typeSymbol == refToSym =>
            // Naming convention: RefTo fields end in `Id`. The framework derives a resolved
            // accessor with the same name minus the suffix (e.g. `chatId: RefTo[ChatThread]` →
            // `def chat(using Db): ChatThread`). Self-id (`id: RefTo[Self]`) is the framework's
            // own field — exempt from the convention since it's the storage of the entity's
            // own ref (no `xId` / `x` split makes sense there).
            if fieldName != "id" && !fieldName.endsWith("Id") then
              val targetName = target.typeSymbol.name
              val suggested = fieldName + "Id"
              report.errorAndAbort(
                s"derives MarcelEntity: field '$fieldName: ${tpe.show}' must end in 'Id'. " +
                  s"Convention: storage holds the typed id; the resolved accessor is auto-derived " +
                  s"as the field name minus the suffix. Rename to '$suggested: ${tpe.show}' " +
                  s"(accessor will be `$fieldName: $targetName`)."
              )
            val targetName = lowercaseFirst(target.typeSymbol.name)
            val policyExpr: Expr[OnDeleteRule] = explicitOnDelete match
              case Some(OnDeleteRule.Nullify) if !isOption =>
                report.errorAndAbort(
                  s"@onDelete($entityName.$fieldName, OnDeleteRule.Nullify) requires the field to be " +
                    s"Option[RefTo[${target.typeSymbol.name}]] — current type is " +
                    s"RefTo[${target.typeSymbol.name}] (required). Either make the ref optional, " +
                    s"or pick Cascade/Restrict."
                )
              case Some(OnDeleteRule.Cascade) if isFrameworkSystemEntity(target.typeSymbol) =>
                // Cascade would delete this app row when the system row it points at is removed.
                // System entities (User, …) are framework-owned durable rows; app data never
                // cascade-deletes off their lifecycle. Restrict/Nullify are the only sane policies.
                report.errorAndAbort(
                  s"@onDelete($entityName.$fieldName, OnDeleteRule.Cascade) targets " +
                    s"${target.typeSymbol.name}, a framework-owned @systemEntity. Cascade would " +
                    s"delete $entityName rows when a ${target.typeSymbol.name} row is removed, but " +
                    s"system rows are managed by the framework and never cascade app data. Use " +
                    s"OnDeleteRule.Restrict (the default for a required ref) or make the ref " +
                    s"Option[RefTo[${target.typeSymbol.name}]] with Nullify."
                )
              case Some(p) => onDeletePolicyExpr(p)
              case None =>
                // Default per optionality: required → Restrict, optional → Nullify.
                if isOption then '{ OnDeleteRule.Nullify } else '{ OnDeleteRule.Restrict }
            (
              '{
                FieldDef.Ref(
                  required = $req,
                  entity = EntityName(${ Expr(targetName) }),
                  onDelete = $policyExpr
                )
              },
              false
            )

          // List[RefTo[X]]: many-to-many. Not yet supported with referential-integrity semantics
          // (no FieldDef.RefList variant — deleting a target doesn't invalidate the list). Catch
          // this specific shape with a workaround pointer; the Json fallback below technically
          // round-trips it, but storing it as opaque JSON loses ref-integrity and that's almost
          // never what the agent wanted.
          case AppliedType(ctor, List(elem)) if ctor.typeSymbol == listSym && (elem.dealias match
                case AppliedType(refCtor, _) => refCtor.typeSymbol == refToSym
                case _ => false) =>
            val target = elem.dealias match
              case AppliedType(_, List(t)) => t
              case _ => TypeRepr.of[Any] // unreachable given the guard
            val parentName = lowercaseFirst(fieldName.stripSuffix("Ids"))
            val targetName = target.typeSymbol.name
            report.errorAndAbort(
              s"derives MarcelEntity: field '$fieldName: ${tpe.show}' uses List[RefTo[...]]. " +
                s"Many-to-many lists of refs are not yet supported by the framework " +
                s"(no FieldDef.RefList variant). Workaround: model as a join entity, e.g. " +
                s"`case class Tagged${targetName}(id: RefTo[Tagged${targetName}], createdAt: Instant, " +
                s"updatedAt: Instant, ${parentName}Id: RefTo[Parent], ${lowercaseFirst(targetName)}Id: " +
                s"RefTo[${targetName}])`."
            )

          // Lists of non-ref types (List[String], List[Ref], List[NestedCaseClass]) fall through
          // to the Json fallback below — they don't carry ref semantics so opaque-JSON storage is
          // the right default.
          case _ =>
            // Try sealed enum / sealed trait hierarchy first: when every case is a parameterless
            // singleton, case names become the allowed string values (FieldDef.Enum, plain-string
            // wire format via EnumCodec). Sum types with parameter cases fall through to the Json
            // fallback below — they have associated data and need the structural codec.
            val s = tpe.typeSymbol
            if isStringEnumType(tpe) then
              val cases = s.children.map(_.name)
              (
                '{
                  FieldDef.Enum(
                    required = $req,
                    enumName = EnumName(${ Expr(s.name) }),
                    values = ${ Expr(cases) },
                    default = None
                  )
                },
                false
              )
            else
              // Json escape hatch: any field with `Encoder[T]` + `Decoder[T]` in scope maps to
              // FieldDef.Json. Storage is opaque (any non-null JSON passes), case class codec
              // handles the round-trip. Use this for nested case classes, lists, sum types with
              // parameter cases, and other shapes the framework doesn't structurally model.
              val hasCodec: Boolean = tpe.asType match
                case '[t] =>
                  Expr.summon[io.circe.Encoder[t]].isDefined &&
                  Expr.summon[io.circe.Decoder[t]].isDefined
              if hasCodec then
                // FieldDef.Json storage is opaque to every framework subsystem that understands
                // refs: referential integrity (onDelete cascade/restrict/nullify), back-reference
                // scans, uniqueness, lints. A RefTo nested inside a Json-backed shape silently
                // escapes all of them — deleting the target leaves dangling refs with no error.
                // Reject at derivation so the relationship gets modeled structurally instead.
                val isRefTo: TypeRepr => Boolean =
                  case AppliedType(ctor, _) => !canNestRefs && ctor.typeSymbol == refToSym
                  case _ => false
                val isFile: TypeRepr => Boolean = _ =:= TypeRepr.of[StoredFileRef]
                findNested(tpe)(hit => isRefTo(hit) || isFile(hit)).foreach { case (path, hit) =>
                  val (nested, consequence) =
                    if isFile(hit) then
                      (
                        "StoredFileRef",
                        "the framework finds stored files only through StoredFileRef and " +
                          "Option[StoredFileRef] fields."
                      )
                    else
                      val targetName =
                        hit.typeArgs.headOption.map(_.typeSymbol.name).getOrElse("?")
                      (
                        s"RefTo[$targetName]",
                        "onDelete policies, back-reference queries and uniqueness cannot see " +
                          "it, so deleting the target leaves dangling refs behind."
                      )
                  report.errorAndAbort(
                    s"derives MarcelEntity: field '$fieldName: ${tpe.show}' on $entityName maps " +
                      s"to FieldDef.Json (opaque storage) but contains $nested at '$path'. " +
                      s"Inside a Json field it is invisible to the framework: $consequence " +
                      s"Promote it to a top-level field on $entityName, or extract the nested " +
                      s"shape into its own entity (one row per element) carrying the $nested " +
                      "as a normal field."
                  )
                }
                ('{ FieldDef.Json(required = $req) }, true)
              else
                report.errorAndAbort(
                  s"derives MarcelEntity: cannot map field '$fieldName' of type ${tpe.show} to a FieldDef. " +
                    "Supported structural variants: String, Int, Long, Double, Boolean, LocalDate, " +
                    "Instant, sealed enum (all singletons), RefTo[E], or Option of any of those. " +
                    "For other shapes (nested case classes, lists, sum types with parameter cases), " +
                    "add `derives MarcelCodec` (or another `Encoder`/`Decoder` pair) and the field " +
                    "will map to FieldDef.Json automatically."
                )
    }

  private def primitiveFieldDef(using
      q: Quotes
  )(
      tpe: q.reflect.TypeRepr,
      required: Expr[Boolean]
  ): Option[Expr[FieldDef]] =
    tpe.asType match
      case '[t] =>
        Expr.summon[MarcelPrimitive[t]].map(p => '{ $p.fieldDef($required) })

  private def primitiveConstraints(using
      q: Quotes
  )(
      tpe: q.reflect.TypeRepr
  ): Option[Expr[List[FieldConstraint]]] =
    tpe.asType match
      case '[t] =>
        Expr.summon[MarcelPrimitive[t]].map(p => '{ $p.constraints })

  /** Read every `@uniqueKeys(...)` / `@uniqueKeysNormalized(...)` annotation on the entity class
    * and synthesize the `List[UniqueKey]` expression handed to the `EntityDef` constructor.
    *
    * Each annotation must have at least one string literal argument. Every named field must exist
    * on the case class — typo'd field names fail compile here rather than silently at runtime.
    * Fields stored as `FieldDef.Json` (the codec escape hatch) are rejected: uniqueness would
    * compare raw JSON values, which is semantically meaningless as a key.
    */
  private def buildUniquenessExpr(using
      q: Quotes
  )(
      sym: q.reflect.Symbol,
      fieldNames: Set[String],
      jsonFieldNames: Set[String],
      entityName: String
  ): Expr[List[UniqueKey]] =
    import q.reflect.*
    val keyExprs: List[Expr[UniqueKey]] = sym.annotations.flatMap { ann =>
      val normalized =
        if ann.tpe <:< TypeRepr.of[uniqueKeysNormalized] then Some(true)
        else if ann.tpe <:< TypeRepr.of[uniqueKeys] then Some(false)
        else None
      normalized.map { norm =>
        val annName = if norm then "@uniqueKeysNormalized" else "@uniqueKeys"
        val fields = extractStringVarargs(ann).getOrElse {
          report.errorAndAbort(
            s"$annName arguments on $entityName must be string literals — " +
              "no variables, no expressions. Got: " + ann.show
          )
        }
        if fields.isEmpty then
          report.errorAndAbort(
            s"$annName on $entityName must list at least one field"
          )
        val unknown = fields.find(f => !fieldNames.contains(f))
        unknown.foreach { f =>
          report.errorAndAbort(
            s"$annName on $entityName references unknown field '$f'. " +
              s"Known fields: ${fieldNames.toList.sorted.mkString(", ")}"
          )
        }
        fields.find(jsonFieldNames.contains).foreach { f =>
          report.errorAndAbort(
            s"$annName on $entityName references field '$f', which is stored as opaque JSON " +
              "(FieldDef.Json). Json fields cannot be unique keys: uniqueness would compare raw " +
              "JSON values, which is unbounded in size and has no meaningful key semantics. " +
              "Use a scalar field (String, number, Boolean, date, enum, RefTo) as the key — " +
              "e.g. extract the identifying value into its own field and declare that one unique."
          )
        }
        '{ UniqueKey(${ Expr(fields) }, normalized = ${ Expr(norm) }) }
      }
    }
    Expr.ofList(keyExprs)

  private def hasSystemAnnotation(using q: Quotes)(sym: q.reflect.Symbol): Boolean =
    import q.reflect.*
    sym.annotations.exists(_.tpe <:< TypeRepr.of[systemEntity])

  // Integrity checks follow neither the live carrier link nor attempt history.
  private val NestedRefFields: Set[(String, String)] =
    Set("execution", "attempts").map("marcel.effects.TrackedEffect" -> _)

  // @systemEntity is public; only package `marcel` makes a real system entity.
  private[marcel] def isFrameworkSystemEntity(using q: Quotes)(sym: q.reflect.Symbol): Boolean =
    hasSystemAnnotation(sym) && sym.fullName.startsWith("marcel.")

  /** True when the entity carries `@unbounded`. Shared with `TypedDbMacro`, which narrows the
    * client-side query surface for partial entities at expansion time.
    */
  private[marcel] def hasUnboundedAnnotation(using q: Quotes)(sym: q.reflect.Symbol): Boolean =
    import q.reflect.*
    sym.annotations.exists(_.tpe <:< TypeRepr.of[unbounded])

  /** True when the entity carries `@ephemeral`. Also read off a ref target's symbol in
    * `validateEphemeralRefs` to enforce the durable→ephemeral ban.
    */
  private[marcel] def hasEphemeralAnnotation(using q: Quotes)(sym: q.reflect.Symbol): Boolean =
    import q.reflect.*
    sym.annotations.exists(_.tpe <:< TypeRepr.of[ephemeral])

  /** Compile-time ban: a durable (non-`@ephemeral`) entity must not hold a `RefTo[X]` (or
    * `Option[RefTo[X]]`) where `X` is `@ephemeral`. A durable row survives restart (replayed from
    * the log) but an ephemeral target does not, so such a ref would dangle. The reverse direction
    * (ephemeral → durable) is always allowed. No-op for ephemeral entities. The `id: RefTo[Self]`
    * field is exempt (an ephemeral entity's self-id points at itself, an ephemeral target, which is
    * fine; a durable entity's self points at a durable target anyway). `List[RefTo[X]]` shapes are
    * already rejected by `mapTypeToFieldDef`, so this pass only needs the singular/optional forms.
    */
  private def validateEphemeralRefs[A: Type](using
      q: Quotes
  )(
      entityTpe: q.reflect.TypeRepr,
      entityIsEphemeral: Boolean,
      entityName: String
  ): Unit =
    import q.reflect.*
    if entityIsEphemeral then return
    val sym = entityTpe.typeSymbol
    val refToSym = TypeRepr.of[RefTo[Any]].typeSymbol
    sym.caseFields.foreach { f =>
      if f.name == "id" then ()
      else
        val ftype = entityTpe.memberType(f)
        val (innerType, _) = unwrapOption(ftype)
        innerType.dealias match
          case AppliedType(ctor, List(target)) if ctor.typeSymbol == refToSym =>
            if hasEphemeralAnnotation(target.typeSymbol) then
              report.errorAndAbort(
                s"derives MarcelEntity: $entityName is a durable entity but field " +
                  s"'${f.name}: ${ftype.show}' references the @ephemeral entity " +
                  s"'${target.typeSymbol.name}'. A durable row survives restart (replayed from the " +
                  s"log) while an ephemeral row does not, so this ref would dangle after a restart. " +
                  s"The allowed direction is the reverse — an @ephemeral entity may reference a " +
                  s"durable one. Fix: drop @ephemeral from ${target.typeSymbol.name}, or model the " +
                  s"link from the ephemeral side (put the RefTo on ${target.typeSymbol.name})."
              )
          case _ => ()
    }

  private[marcel] def ownedByFieldOf(using q: Quotes)(sym: q.reflect.Symbol): Option[String] =
    import q.reflect.*
    sym.annotations.collectFirst {
      case ann if ann.tpe <:< TypeRepr.of[ownedBy] =>
        ann match
          case Apply(_, List(Literal(StringConstant(field)))) => Some(field)
          case _ => None
    }.flatten

  /** Read and validate the `@ownedBy` annotation: at most one per entity, string-literal field
    * name, field exists, and the field is a required `RefTo[User]`. Optional owners are rejected on
    * purpose — an ownerless row has no authorization subject; entities creatable by anonymous users
    * should use an `authenticated`/`public` write rule instead of ownership.
    */
  private def collectOwnedBy(using
      q: Quotes
  )(
      tpe: q.reflect.TypeRepr,
      sym: q.reflect.Symbol,
      entityName: String
  ): Option[String] =
    import q.reflect.*
    val anns = sym.annotations.filter(_.tpe <:< TypeRepr.of[ownedBy])
    if anns.isEmpty then None
    else if anns.sizeIs > 1 then
      report.errorAndAbort(
        s"@ownedBy on $entityName declared more than once — an entity has at most one owner field."
      )
    else
      val field = ownedByFieldOf(sym).getOrElse {
        report.errorAndAbort(
          s"@ownedBy on $entityName must take a single string literal field name — " +
            s"no variables, no expressions. Got: ${anns.head.show}"
        )
      }
      val fieldSym = sym.caseFields.find(_.name == field).getOrElse {
        report.errorAndAbort(
          s"@ownedBy on $entityName references unknown field '$field'. " +
            s"Known fields: ${sym.caseFields.map(_.name).sorted.mkString(", ")}"
        )
      }
      val ftype = tpe.memberType(fieldSym)
      val refToUserTpe = TypeRepr.of[RefTo].appliedTo(TypeRepr.of[User])
      if !(ftype =:= refToUserTpe) then
        report.errorAndAbort(
          s"@ownedBy on $entityName: field '$field' must be a required RefTo[User], " +
            s"got ${ftype.show}. Ownership needs a definite owner — for rows creatable by " +
            s"anonymous users, drop @ownedBy and declare a WriteRule.authenticated/public " +
            s"write rule instead."
        )
      Some(field)

  /** Read every `@onDelete(fieldName, policy)` annotation on the entity class and return a
    * meta-level map from field name → policy. Validates: at least one annotation per field, policy
    * is a literal `OnDeleteRule` enum case, field name is a string literal, field exists on the
    * case class. Type-level validation (field must be a ref; Nullify requires Option) is deferred
    * to `mapTypeToFieldDef`, which already has the per-field type info.
    */
  private def collectOnDeletePolicies(using
      q: Quotes
  )(
      sym: q.reflect.Symbol,
      fieldNames: Set[String],
      entityName: String
  ): Map[String, OnDeleteRule] =
    import q.reflect.*
    sym.annotations.foldLeft(Map.empty[String, OnDeleteRule]) { (acc, ann) =>
      if ann.tpe <:< TypeRepr.of[onDelete] then
        val (field, policy) = extractOnDeleteArgs(ann).getOrElse {
          report.errorAndAbort(
            s"@onDelete on $entityName must take a string literal and an OnDeleteRule enum case " +
              s"(OnDeleteRule.Cascade/Restrict/Nullify). Got: ${ann.show}"
          )
        }
        if !fieldNames.contains(field) then
          report.errorAndAbort(
            s"@onDelete on $entityName references unknown field '$field'. " +
              s"Known fields: ${fieldNames.toList.sorted.mkString(", ")}"
          )
        if acc.contains(field) then
          report.errorAndAbort(
            s"@onDelete on $entityName declared more than once for field '$field' — " +
              s"pick a single policy per field."
          )
        acc.updated(field, policy)
      else acc
    }

  /** Lift an `OnDeleteRule` value into its `Expr` form. Used to inject the meta-level policy
    * (resolved from annotations + defaults) into the quoted `FieldDef.Ref` constructor.
    */
  private def onDeletePolicyExpr(using q: Quotes)(p: OnDeleteRule): Expr[OnDeleteRule] = p match
    case OnDeleteRule.Cascade => '{ OnDeleteRule.Cascade }
    case OnDeleteRule.Restrict => '{ OnDeleteRule.Restrict }
    case OnDeleteRule.Nullify => '{ OnDeleteRule.Nullify }

  /** Decode an `@onDelete` annotation term into `(fieldName, policy)`. Returns `None` when either
    * arg is not a literal (string literal for the field, enum-case reference for the policy) — the
    * caller turns `None` into a precise compile error.
    */
  private def extractOnDeleteArgs(using
      q: Quotes
  )(
      ann: q.reflect.Term
  ): Option[(String, OnDeleteRule)] =
    import q.reflect.*
    ann match
      case Apply(_, List(Literal(StringConstant(field)), policyTerm)) =>
        // The annotation's signature pins policyTerm's type to OnDeleteRule; we only need to
        // identify which case. Both `OnDeleteRule.Cascade` (Select) and `Cascade` after import
        // (Ident) appear here, so match on the symbol name.
        val policyName: Option[String] = policyTerm match
          case Select(_, n) => Some(n)
          case Ident(n) => Some(n)
          case _ => None
        policyName.flatMap {
          case "Cascade" => Some((field, OnDeleteRule.Cascade))
          case "Restrict" => Some((field, OnDeleteRule.Restrict))
          case "Nullify" => Some((field, OnDeleteRule.Nullify))
          case _ => None
        }
      case _ => None

  private def extractStringVarargs(using
      q: Quotes
  )(
      ann: q.reflect.Term
  ): Option[List[String]] =
    import q.reflect.*
    ann match
      case Apply(_, List(Typed(Repeated(args, _), _))) =>
        args.foldRight[Option[List[String]]](Some(Nil)) { (a, accO) =>
          accO.flatMap { acc =>
            a match
              case Literal(StringConstant(s)) => Some(s :: acc)
              case _ => None
          }
        }
      case _ => None
