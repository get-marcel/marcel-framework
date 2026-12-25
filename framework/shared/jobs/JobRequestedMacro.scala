package marcel.jobs

import marcel.async.{JobDataMode, PreparedCodec, PreparedPayloadMigration}
import marcel.effects.EffectRequestedMeta
import marcel.macros.ContextRefMacro
import marcel.schema.PreparedSchemaFingerprint

import scala.quoted.*

object JobRequestedMacro:

  def deriveCapturedImpl[J <: JobRequested: Type](using q: Quotes): Expr[JobRequestedMeta[J]] =
    deriveImpl[J]('{ JobDataMode.CapturedAtRequest }, None)

  def deriveLatestImpl[J <: JobRequested: Type](using q: Quotes): Expr[JobRequestedMeta[J]] =
    deriveImpl[J]('{ JobDataMode.LatestAtEachAttempt }, None)

  def deriveMaterializedImpl[J <: JobRequested: Type, P: Type](
      preparedVersion: Expr[Int],
      migrations: Expr[List[PreparedPayloadMigration]]
  )(using q: Quotes): Expr[JobRequestedMeta[J]] =
    import q.reflect.*
    val encoder = Expr
      .summon[io.circe.Encoder[P]]
      .getOrElse(
        report.errorAndAbort(
          s"JobRequested.materialized[${Type.show[J]}, ${Type.show[P]}] needs an " +
            s"io.circe.Encoder[${Type.show[P]}]. Add `derives MarcelCodec` to the prepared type."
        )
      )
    val decoder = Expr
      .summon[io.circe.Decoder[P]]
      .getOrElse(
        report.errorAndAbort(
          s"JobRequested.materialized[${Type.show[J]}, ${Type.show[P]}] needs an " +
            s"io.circe.Decoder[${Type.show[P]}]. Add `derives MarcelCodec` to the prepared type."
        )
      )
    val schemaFingerprint = Expr(PreparedSchemaFingerprint.of[P])
    val codec = '{
      Some(
        EffectRequestedMeta
          .preparedCodec[P]($preparedVersion, $schemaFingerprint, $migrations)(using
            $encoder,
            $decoder
          )
      )
    }
    deriveImpl[J]('{ JobDataMode.MaterializeOnceAtExecution }, Some(codec))

  private def deriveImpl[J <: JobRequested: Type](
      dataMode: Expr[JobDataMode],
      preparedCodecExpr: Option[Expr[Option[PreparedCodec]]]
  )(using q: Quotes): Expr[JobRequestedMeta[J]] =
    import q.reflect.*

    val tpe = TypeRepr.of[J]
    val sym = tpe.typeSymbol

    if !sym.flags.is(Flags.Case) then
      report.errorAndAbort(
        s"JobRequested metadata requires a case class extending JobRequested, got: ${sym.name}"
      )

    val encoderExpr: Expr[io.circe.Encoder[J]] = Expr
      .summon[io.circe.Encoder[J]]
      .getOrElse(
        report.errorAndAbort(
          s"JobRequested metadata for ${sym.name} needs an io.circe.Encoder[${sym.name}] in scope. " +
            s"Add `derives MarcelCodec` to the case class."
        )
      )

    val decoderExpr: Expr[io.circe.Decoder[J]] = Expr
      .summon[io.circe.Decoder[J]]
      .getOrElse(
        report.errorAndAbort(
          s"JobRequested metadata for ${sym.name} needs an io.circe.Decoder[${sym.name}] in scope. " +
            s"Add `derives MarcelCodec` to the case class."
        )
      )

    val extractContextExpr = ContextRefMacro.extractor[J]
    val jobTypeExpr: Expr[String] = Expr(sym.name)
    val prepared = preparedCodecExpr.getOrElse('{ None })

    '{
      val enc = $encoderExpr
      val dec = $decoderExpr
      new JobRequestedMeta[J](
        jobType = $jobTypeExpr,
        dataMode = $dataMode,
        preparedCodec = $prepared,
        extractContext = $extractContextExpr,
        encoder = enc,
        decoder = dec
      )
    }
