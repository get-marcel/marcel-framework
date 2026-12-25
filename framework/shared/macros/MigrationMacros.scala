package marcel.macros

import marcel.core.RefTo
import marcel.evolution.{
  EvolutionBuilder,
  Migration,
  SchemaEvolutionStep,
  TransformFieldDecodeError
}

import scala.quoted.*

/** Macro implementations for the `Migration` API: compile-time validation of the `stableRef` slot
  * literal and the typed schema-evolution builder steps. The split between this file and
  * `migrations.scala` / `Migration.scala` is required by Scala 3 — macros must be compiled before
  * the units that invoke them.
  */
object MigrationMacros:

  private val SlotPattern = """^[a-z][a-z0-9-]*$""".r

  /** Compile-time validator + dispatcher for `Migration.stableRef[E](slot)`. Requires `slot` to be
    * a kebab-case string literal (`^[a-z][a-z0-9-]*$`). Splices to the runtime entry point
    * `stableRefRuntime` on the enclosing migration, which handles UUID derivation + slot-collision
    * tracking.
    */
  def deriveStableRef[E: Type](
      thisMigration: Expr[Migration[?]],
      slot: Expr[String]
  )(using Quotes): Expr[RefTo[E]] =
    import quotes.reflect.*
    slot.value match
      case None =>
        report.errorAndAbort(
          "Migration.stableRef requires a string literal slot (compile-time constant), not a " +
            "computed value. e.g. stableRef[ChatThread](\"initial-thread\")"
        )
      case Some(s) if !SlotPattern.matches(s) =>
        report.errorAndAbort(
          s"Migration.stableRef: slot \"$s\" must match $SlotPattern (kebab-case, " +
            "starts with a letter). e.g. \"initial-thread\", \"default-workspace\"."
        )
      case Some(s) =>
        '{ $thisMigration.stableRefRuntime[E](${ Expr(s) }) }

/** Macro impls for the typed schema-evolution builder. Each method inspects `E`'s case class via
  * its Mirror-equivalent (`TypeRepr.typeSymbol.caseFields`) and produces a `SchemaEvolutionStep`
  * value or aborts compile with a targeted error.
  *
  * All four methods operate on a literal field name `Expr[String]` (so we can validate against the
  * case class at expansion time) and a builder receiver `Expr[EvolutionBuilder[E]]` (so we can
  * splice `.append(step)` cleanly).
  */
object SchemaEvolutionMacros:

  /** Pull the literal string out of an Expr; abort if it isn't a compile-time constant. Used by
    * every builder method since the case-class invariants need the name at macro time.
    */
  private def literalString(field: String, e: Expr[String])(using Quotes): String =
    e.value match
      case Some(s) => s
      case None =>
        quotes.reflect.report.errorAndAbort(
          s"$field must be a string literal known at compile time"
        )

  /** Map `E`'s case field name → its (concrete) type, used by every step to check membership and
    * pull the encoder/decoder type for a given field.
    */
  private def caseFieldTypes[E: Type](using
      q: Quotes
  ): Map[String, q.reflect.TypeRepr] =
    import q.reflect.*
    val tpe = TypeRepr.of[E]
    val sym = tpe.typeSymbol
    sym.caseFields.iterator
      .map(f => f.name -> tpe.memberType(f))
      .toMap

  private def availableFields[E: Type](using Quotes): String =
    caseFieldTypes[E].keys.toList.sorted.mkString(", ")

  /** Summon `Encoder[T]` at compile time, given a `TypeRepr` for T. Abort if not in scope. */
  private def summonEncoder(using
      q: Quotes
  )(at: q.reflect.TypeRepr, ctx: String): Expr[io.circe.Encoder[Any]] =
    import q.reflect.*
    at.asType match
      case '[t] =>
        Expr.summon[io.circe.Encoder[t]] match
          case Some(e) =>
            // Up-cast to Encoder[Any] for use in the synthesized step; the value passed at
            // runtime is typed as `t`, so the contravariant position is safe.
            '{ ${ e }.asInstanceOf[io.circe.Encoder[Any]] }
          case None =>
            report.errorAndAbort(
              s"$ctx: no io.circe.Encoder[${at.show}] in scope. " +
                "Add `derives MarcelCodec` on the related entity/case class (NOT " +
                "`Codec.AsObject` — see `MarcelCodec` docs for the `Instant` footgun)."
            )

  /** `addField`: assert `name` is present on `E`, that the default's static type matches the
    * field's type, then emit `AddField(name, encoder(default))`. Encoder is summoned at compile
    * time for the field's type.
    */
  def addField[E: Type, T: Type](
      builder: Expr[EvolutionBuilder[E]],
      nameExpr: Expr[String],
      default: Expr[T]
  )(using q: Quotes): Expr[EvolutionBuilder[E]] =
    import q.reflect.*
    val name = literalString("addField name", nameExpr)
    val fields = caseFieldTypes[E]
    val fieldType = fields.getOrElse(
      name,
      report.errorAndAbort(
        s"addField on ${TypeRepr.of[E].show}: field \"$name\" not found. " +
          s"Available fields: ${availableFields[E]}. " +
          "Add the field to the case class first, then declare the evolution."
      )
    )
    val defaultType = TypeRepr.of[T].widen
    if !(defaultType <:< fieldType) then
      report.errorAndAbort(
        s"addField on ${TypeRepr.of[E].show}.$name: field type is ${fieldType.show}, " +
          s"but default's type is ${defaultType.show}."
      )
    val encoderExpr = summonEncoder(fieldType, s"addField on ${TypeRepr.of[E].show}.$name")
    '{
      $builder.append(
        SchemaEvolutionStep.AddField(${ Expr(name) }, ${ encoderExpr }.apply($default))
      )
    }

  /** `removeField`: assert `name` is ABSENT from `E`'s current case fields. Surface the typo
    * proactively — if the field were still there, the evolution would silently no-op once the
    * stored row's data was re-projected (extra Json keys are ignored by the decoder).
    */
  def removeField[E: Type](
      builder: Expr[EvolutionBuilder[E]],
      nameExpr: Expr[String]
  )(using q: Quotes): Expr[EvolutionBuilder[E]] =
    import q.reflect.*
    val name = literalString("removeField name", nameExpr)
    if caseFieldTypes[E].contains(name) then
      report.errorAndAbort(
        s"removeField on ${TypeRepr.of[E].show}: field \"$name\" still exists in the case " +
          "class. Remove it from the case class first, or use renameField if you meant rename."
      )
    '{ $builder.append(SchemaEvolutionStep.RemoveField(${ Expr(name) })) }

  /** `renameField`: assert `from` is GONE from `E` (old name) and `to` is PRESENT (new name).
    * Mismatch on either side means the user wrote the evolution before reshaping the case class.
    */
  def renameField[E: Type](
      builder: Expr[EvolutionBuilder[E]],
      fromExpr: Expr[String],
      toExpr: Expr[String]
  )(using q: Quotes): Expr[EvolutionBuilder[E]] =
    import q.reflect.*
    val from = literalString("renameField from", fromExpr)
    val to = literalString("renameField to", toExpr)
    val fields = caseFieldTypes[E]
    if fields.contains(from) then
      report.errorAndAbort(
        s"renameField on ${TypeRepr.of[E].show}: source field \"$from\" still exists in the " +
          "case class. Rename the field in the case class first."
      )
    if !fields.contains(to) then
      report.errorAndAbort(
        s"renameField on ${TypeRepr.of[E].show}: target field \"$to\" not found. " +
          s"Available fields: ${availableFields[E]}."
      )
    '{
      $builder.append(
        SchemaEvolutionStep.RenameField(${ Expr(from) }, ${ Expr(to) })
      )
    }

  /** `transformField`: assert `name` is present on `E` and that the lambda's return type matches
    * the field's current type. Builds a `Json => Json` adapter using the OldT decoder and the NewT
    * encoder — both summoned at compile time and provided by the call site.
    */
  def transformField[E: Type, OldT: Type, NewT: Type](
      builder: Expr[EvolutionBuilder[E]],
      nameExpr: Expr[String],
      transform: Expr[OldT => NewT]
  )(using q: Quotes): Expr[EvolutionBuilder[E]] =
    import q.reflect.*
    val name = literalString("transformField name", nameExpr)
    val fields = caseFieldTypes[E]
    val fieldType = fields.getOrElse(
      name,
      report.errorAndAbort(
        s"transformField on ${TypeRepr.of[E].show}: field \"$name\" not found. " +
          s"Available fields: ${availableFields[E]}."
      )
    )
    val newType = TypeRepr.of[NewT].widen
    if !(newType <:< fieldType) then
      report.errorAndAbort(
        s"transformField on ${TypeRepr.of[E].show}.$name: field type is ${fieldType.show}, " +
          s"but transform returns ${newType.show}."
      )
    // Summon both codecs HERE (splice context) so the inline body's framework givens for
    // `Instant` outrank circe's defaults. Callers never pass them explicitly.
    val oldDecoderExpr = Expr
      .summon[io.circe.Decoder[OldT]]
      .getOrElse(
        report.errorAndAbort(
          s"transformField on ${TypeRepr.of[E].show}.$name: no io.circe.Decoder[${TypeRepr.of[OldT].show}] " +
            s"in scope (needed to decode the field's old value during projection)."
        )
      )
    val newEncoderExpr = Expr
      .summon[io.circe.Encoder[NewT]]
      .getOrElse(
        report.errorAndAbort(
          s"transformField on ${TypeRepr.of[E].show}.$name: no io.circe.Encoder[${newType.show}] " +
            s"in scope (needed to encode the transformed value)."
        )
      )
    val ctx = s"transformField on ${TypeRepr.of[E].show}.$name"
    val oldTypeName = TypeRepr.of[OldT].show
    '{
      val adapter: io.circe.Json => io.circe.Json = (j: io.circe.Json) =>
        $oldDecoderExpr.decodeJson(j) match
          case Right(v) => $newEncoderExpr.apply($transform(v))
          // Decode failure: the stored value doesn't match the declared OldT. Fail loudly —
          // passing the raw JSON through would let wrong-but-decodable values survive the
          // migration unnoticed and corrupt the projection silently. A migration that needs
          // to handle mixed shapes can use `.custom`.
          case Left(err) =>
            val rendered = j.noSpaces
            val shown = if rendered.length > 200 then rendered.take(200) + "…" else rendered
            throw TransformFieldDecodeError(
              s"${${ Expr(ctx) }}: stored value $shown does not decode as " +
                s"${${ Expr(oldTypeName) }} (${err.getMessage}). The evolution's OldT does " +
                "not match the value in the log — fix OldT, or use `.custom` to handle " +
                "mixed shapes."
            )
      $builder.append(SchemaEvolutionStep.TransformField(${ Expr(name) }, adapter))
    }
