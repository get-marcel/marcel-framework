package marcel.macros

import marcel.core.{Created, EventDraft, RefTarget, RefTo, encodeAsMap}
import marcel.entity.{MarcelEntity, User}
import marcel.forms.ValidationError

import java.time.Instant

import scala.quoted.*

object EventDraftMacro:

  def createEntityImpl[A: Type, B: Type](
      value: Expr[B],
      refOverride: Expr[Option[RefTarget[A]]]
  )(using q: Quotes): Expr[Created[A]] =
    val (aSym, bSym, aTpe, bTpe) = caseClassPair[A, B]("createEntity")
    // The @ownedBy owner field is framework-managed like id/createdAt/updatedAt: excluded from
    // the input shape, stamped from the txn actor by the runtime (and by the optimistic client).
    val ownedField = MarcelEntityMacro.ownedByFieldOf(aSym)
    val aDataFields = dataFieldsOf(aTpe, aSym)
      .filterNot(f => ownedField.contains(f._1))
    val bFields = caseFieldsOf(bTpe, bSym)
    validateExactMatch(aSym, bSym, aDataFields, bFields, ownedField)

    val me = summonMarcelEntity[A](aSym)
    val bEnc = summonEncoder[B](bSym)

    // Compute previewId / draftOverride ONCE in the outer quoted block so the preview's
    // `entity.id` and the draft's `refOverride` always share the same tempid sentinel — that
    // identity is what lets `TempidSubstitution` resolve forward references inside a single batch.
    // The constructor call is built in the inner splice, which gets a fresh `Quotes` instance —
    // so all symbol / TypeRepr work has to be redone with the inner reflect, not closed over from
    // the outer Quotes.
    //
    // Preview timestamps are the deterministic `Created.PlaceholderTimestamp` sentinel, NOT a
    // wall-clock read: the runtime stamps real timestamps from the envelope at append, this macro
    // expands on Scala.js too (optimistic call sites, no `ports.clock` there), and a raw
    // `System.currentTimeMillis()` would leak non-determinism into handlers/tests through any code
    // that reads the preview.
    '{
      val refResult = RefTarget.previewIdAndDraftOverride($refOverride)
      val previewIdVal: RefTo[A] = refResult._1
      val draftOverrideVal: Option[RefTarget[A]] = refResult._2
      val nowVal: Instant = Created.PlaceholderTimestamp
      val preview: A =
        ${ synthesizeEntityPreview[A, B](value, '{ previewIdVal }, '{ nowVal }) }
      val draft = EventDraft.EntityCreated(
        $me.entityDef.name,
        encodeAsMap[B]($value)(using $bEnc),
        draftOverrideVal
      )
      Created(preview, draft)
    }

  def createEntityValidatedImpl[A: Type, B: Type](
      value: Expr[B],
      refOverride: Expr[Option[RefTarget[A]]]
  )(using q: Quotes): Expr[Either[List[ValidationError], Created[A]]] =
    val created = createEntityImpl[A, B](value, refOverride)
    val (aSym, _, _, _) = caseClassPair[A, B]("createEntity.validated")
    val me = summonMarcelEntity[A](aSym)
    '{
      val createdValue = $created
      $me.entityDef.validator.validate(createdValue.entity) match
        case Nil => Right(createdValue)
        case errors => Left(errors)
    }

  /** Macro helper: build the `new A(id = previewId, createdAt = placeholderTs, updatedAt =
    * placeholderTs, fX = value.fX, ...)` term. Handles the `RefTarget[E]` → `RefTo[E]` divergence
    * allowed by `validateExactMatch` (apps can declare `NewX.parentId: RefTarget[Parent]` while
    * `X.parentId: RefTo[Parent]`).
    *
    * Runs in its own `Quotes` (the inner splice), so it recomputes all reflective info from
    * `Type[A]` / `Type[B]` rather than receiving it from the outer macro.
    */
  private def synthesizeEntityPreview[A: Type, B: Type](
      value: Expr[B],
      previewId: Expr[RefTo[A]],
      placeholderTs: Expr[Instant]
  )(using q: Quotes): Expr[A] =
    import q.reflect.*

    val aTpe = TypeRepr.of[A]
    val bTpe = TypeRepr.of[B]
    val aSym = aTpe.typeSymbol
    val bSym = bTpe.typeSymbol
    val aDataFields = dataFieldsOf(aTpe, aSym)
    val bByName = caseFieldsOf(bTpe, bSym).toMap
    val ownedField = MarcelEntityMacro.ownedByFieldOf(aSym)

    val dataArgs: List[Term] = aDataFields.map { case (fieldName, aFieldType) =>
      if ownedField.contains(fieldName) then
        // The owner field has no source on the input shape (excluded by construction) — the
        // preview carries the deterministic sentinel; the real owner is stamped at append
        // (runtime, from the txn actor) and at optimistic dispatch (client, from the viewer).
        '{ RefTo[User](Created.PlaceholderOwnerId) }.asTerm
      else
        val bFieldType = bByName(fieldName)
        val raw: Term = Select.unique(value.asTerm, fieldName)
        if aFieldType =:= bFieldType then raw
        else previewConvertRefField(raw, aFieldType, bFieldType)
    }

    // Constructor application order: (id, createdAt, updatedAt, <data fields...>). Mirrors the
    // ordering `MarcelEntityMacro.validateFrameworkFields` enforces on the case class.
    val ctor = aTpe.typeSymbol.primaryConstructor
    val ctorArgs: List[Term] =
      List(previewId.asTerm, placeholderTs.asTerm, placeholderTs.asTerm) ++ dataArgs

    val tpt = TypeTree.of[A]
    val newCall = Select(New(tpt), ctor).appliedToArgs(ctorArgs)
    newCall.asExprOf[A]

  /** Convert a `value.fieldName` term whose static type is `RefTarget[E]` (or
    * `Option[RefTarget[E]]`) into a value of the entity's declared `RefTo[E]` (or
    * `Option[RefTo[E]]`) shape, for the preview's case-class arguments. The macro already verified
    * compatibility in `validateExactMatch`; this only generates the runtime adapter call.
    */
  private def previewConvertRefField(using
      q: Quotes
  )(
      raw: q.reflect.Term,
      aFieldType: q.reflect.TypeRepr,
      bFieldType: q.reflect.TypeRepr
  ): q.reflect.Term =
    import q.reflect.*

    // The A-side is `RefTo[E]` (or `Option[RefTo[E]]`); the B-side is `RefTarget[E]` (or option).
    // We need to extract the underlying entity type `E` so the `RefTarget.toPreviewRefTo[E]` call
    // is typed correctly — `Option[RefTo[E]]`'s inner is `RefTo[E]`, NOT `E`, so we have to
    // dealias one more level into the `RefTo` constructor.
    val (aInner, aIsOpt) = unwrapOption(aFieldType)
    val (_, bIsOpt) = unwrapOption(bFieldType)

    val entityTpe: TypeRepr = aInner.dealias match
      case AppliedType(_, List(inner)) => inner
      case other =>
        sys.error(
          s"BUG in EventDraftMacro.previewConvertRefField: expected RefTo[E] shape, got ${other.show}"
        )

    if aIsOpt && bIsOpt then
      // `Option[RefTarget[E]]` → `Option[RefTo[E]]`: `.map(RefTarget.toPreviewRefTo)`
      entityTpe.asType match
        case '[t] =>
          val bExpr = raw.asExprOf[Option[RefTarget[t]]]
          '{ $bExpr.map(RefTarget.toPreviewRefTo[t]) }.asTerm
    else
      // `RefTarget[E]` → `RefTo[E]`: direct call.
      entityTpe.asType match
        case '[t] =>
          val bExpr = raw.asExprOf[RefTarget[t]]
          '{ RefTarget.toPreviewRefTo[t]($bExpr) }.asTerm

  private def caseClassPair[A: Type, B: Type](
      caller: String
  )(using
      q: Quotes
  ): (q.reflect.Symbol, q.reflect.Symbol, q.reflect.TypeRepr, q.reflect.TypeRepr) =
    import q.reflect.*
    val aTpe = TypeRepr.of[A]
    val bTpe = TypeRepr.of[B]
    val aSym = aTpe.typeSymbol
    val bSym = bTpe.typeSymbol
    if !aSym.flags.is(Flags.Case) then
      report.errorAndAbort(s"$caller[A]: A must be a case class, got: ${aSym.name}")
    if !bSym.flags.is(Flags.Case) then
      report.errorAndAbort(s"$caller[A, B]: B must be a case class, got: ${bSym.name}")
    (aSym, bSym, aTpe, bTpe)

  private def dataFieldsOf(using
      q: Quotes
  )(
      tpe: q.reflect.TypeRepr,
      sym: q.reflect.Symbol
  ): List[(String, q.reflect.TypeRepr)] =
    sym.caseFields
      .filterNot(f => MarcelEntityMacro.frameworkFieldNames.contains(f.name))
      .map(f => f.name -> tpe.memberType(f))

  private def caseFieldsOf(using
      q: Quotes
  )(
      tpe: q.reflect.TypeRepr,
      sym: q.reflect.Symbol
  ): List[(String, q.reflect.TypeRepr)] =
    sym.caseFields.map(f => f.name -> tpe.memberType(f))

  private def validateExactMatch(using
      q: Quotes
  )(
      aSym: q.reflect.Symbol,
      bSym: q.reflect.Symbol,
      aFields: List[(String, q.reflect.TypeRepr)],
      bFields: List[(String, q.reflect.TypeRepr)],
      ownedField: Option[String]
  ): Unit =
    import q.reflect.*
    import ShapeFieldProblem.*
    val aByName = aFields.toMap
    val bByName = bFields.toMap
    val problems = bFields.map { case (name, bType) =>
      name -> ShapeFieldProblem.of(
        name,
        bType,
        aByName,
        ownedField,
        (entityType, shapeType) =>
          entityType =:= shapeType || compatibleRefField(entityType, shapeType)
      )
    }
    def fieldsWith(problem: ShapeFieldProblem): List[String] =
      problems.collect { case (name, Some(`problem`)) => name }.sorted

    fieldsWith(OwnerField).foreach { owner =>
      report.errorAndAbort(
        s"createEntity[${aSym.name}, ${bSym.name}]: ${bSym.name} cannot declare '$owner' — " +
          s"it is ${aSym.name}'s @ownedBy owner field, managed by the framework. The runtime " +
          s"stamps it from the logged-in actor on create; a caller-supplied owner would be " +
          s"impersonation. Remove it from ${bSym.name}."
      )
    }

    val missing = aByName.keys.filterNot(bByName.contains).toList.sorted
    if missing.nonEmpty then
      report.errorAndAbort(
        s"createEntity[${aSym.name}, ${bSym.name}]: ${bSym.name} is missing required " +
          s"data fields: ${missing.mkString(", ")}."
      )

    val frameworkExtras = fieldsWith(FrameworkManaged)
    if frameworkExtras.nonEmpty then
      report.errorAndAbort(
        s"createEntity[${aSym.name}, ${bSym.name}]: ${bSym.name} cannot declare " +
          s"framework-managed fields: ${frameworkExtras.mkString(", ")}. " +
          s"The runtime owns these — id is minted on create, createdAt/updatedAt are " +
          s"timestamps the runtime sets and bumps. Remove them from ${bSym.name}."
      )
    val dataExtras = fieldsWith(NotOnEntity)
    if dataExtras.nonEmpty then
      report.errorAndAbort(
        s"createEntity[${aSym.name}, ${bSym.name}]: ${bSym.name} has fields not declared " +
          s"on ${aSym.name}: ${dataExtras.mkString(", ")}."
      )

    fieldsWith(OtherType).headOption.foreach { name =>
      report.errorAndAbort(
        s"createEntity[${aSym.name}, ${bSym.name}]: field '$name' is ${aByName(name).show} on " +
          s"${aSym.name} but ${bByName(name).show} on ${bSym.name}."
      )
    }

  /** Allows the input shape's field to be `RefTarget[E]` where the entity's field is `RefTo[E]`
    * (and the same wrapped in `Option`). This is the only relaxation of `=:=`: it lets handlers
    * pass tempids minted via `RefTo.temp[E]()` into `NewX.parentRef = Some(temp)` while the
    * persisted entity carries `Option[RefTo[E]]` (always resolved post-substitution).
    *
    * The asymmetry is intentional: app-author code reads from `db` and gets `RefTo[E]` back, never
    * `RefTarget[E]` — tempids are an internal protocol used during a single command's draft
    * construction, not a part of the entity model.
    */
  private def compatibleRefField(using
      q: Quotes
  )(
      aType: q.reflect.TypeRepr,
      bType: q.reflect.TypeRepr
  ): Boolean =
    import q.reflect.*

    def ownedByMarcel(sym: Symbol): Boolean = sym.maybeOwner.fullName.startsWith("marcel.")

    def appliedNamed(tpe: TypeRepr, ctorName: String): Option[TypeRepr] =
      tpe.dealias match
        case AppliedType(tycon, List(inner))
            if tycon.typeSymbol.name == ctorName && ownedByMarcel(tycon.typeSymbol) =>
          Some(inner)
        case _ => None

    def matchesRefAndTarget(a: TypeRepr, b: TypeRepr): Boolean =
      (appliedNamed(a, "RefTo"), appliedNamed(b, "RefTarget")) match
        case (Some(aE), Some(bE)) => aE =:= bE
        case _ => false

    if matchesRefAndTarget(aType, bType) then true
    else
      // Both wrapped in Option: check the inner types.
      val (aInner, aIsOpt) = unwrapOption(aType)
      val (bInner, bIsOpt) = unwrapOption(bType)
      aIsOpt && bIsOpt && matchesRefAndTarget(aInner, bInner)

  private def summonMarcelEntity[A: Type](using
      q: Quotes
  )(aSym: q.reflect.Symbol): Expr[MarcelEntity[A]] =
    import q.reflect.*
    Expr.summon[MarcelEntity[A]].getOrElse {
      report.errorAndAbort(
        s"EventDraft entry for ${aSym.name}: requires `derives MarcelEntity` on ${aSym.name}."
      )
    }

  private def summonEncoder[B: Type](using
      q: Quotes
  )(bSym: q.reflect.Symbol): Expr[io.circe.Encoder[B]] =
    import q.reflect.*
    Expr.summon[io.circe.Encoder[B]].getOrElse {
      report.errorAndAbort(
        s"EventDraft entry: needs `io.circe.Encoder[${bSym.name}]` in scope. " +
          s"Add `derives MarcelCodec` to ${bSym.name} (not `Codec.AsObject` — see `MarcelCodec` " +
          s"docs for why)."
      )
    }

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
