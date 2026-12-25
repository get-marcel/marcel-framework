package marcel.effects

import marcel.async.{EffectDataMode, PreparedCodec, PreparedPayloadMigration}
import marcel.macros.ContextRefMacro
import marcel.schema.PreparedSchemaFingerprint

import scala.quoted.*

object EffectRequestedMacro:

  def deriveCapturedImpl[E <: EffectRequested[?]: Type](
      deliveryMode: Expr[EffectDeliveryMode]
  )(using q: Quotes): Expr[EffectRequestedMeta[E]] =
    deriveImpl[E](deliveryMode, '{ EffectDataMode.CapturedAtRequest }, None)

  def deriveMaterializedImpl[E <: EffectRequested[?]: Type, P: Type](
      deliveryMode: Expr[EffectDeliveryMode],
      preparedVersion: Expr[Int],
      migrations: Expr[List[PreparedPayloadMigration]]
  )(using q: Quotes): Expr[EffectRequestedMeta[E]] =
    import q.reflect.*
    val encoder = Expr
      .summon[io.circe.Encoder[P]]
      .getOrElse(
        report.errorAndAbort(
          s"EffectRequested.materialized[${Type.show[E]}, ${Type.show[P]}] needs an " +
            s"io.circe.Encoder[${Type.show[P]}]. Add `derives MarcelCodec` to the prepared type."
        )
      )
    val decoder = Expr
      .summon[io.circe.Decoder[P]]
      .getOrElse(
        report.errorAndAbort(
          s"EffectRequested.materialized[${Type.show[E]}, ${Type.show[P]}] needs an " +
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
    deriveImpl[E](deliveryMode, '{ EffectDataMode.MaterializeOnceAtExecution }, Some(codec))

  private def deriveImpl[E <: EffectRequested[?]: Type](
      deliveryMode: Expr[EffectDeliveryMode],
      dataMode: Expr[EffectDataMode],
      preparedCodecExpr: Option[Expr[Option[PreparedCodec]]]
  )(using q: Quotes): Expr[EffectRequestedMeta[E]] =
    import q.reflect.*

    val tpe = TypeRepr.of[E]
    val sym = tpe.typeSymbol

    if !sym.flags.is(Flags.Case) then
      report.errorAndAbort(
        s"EffectRequested metadata requires a case class extending EffectRequested, " +
          s"got: ${sym.name}"
      )

    val effectTypeStr = sym.name

    val encoderExpr: Expr[io.circe.Encoder[E]] = Expr
      .summon[io.circe.Encoder[E]]
      .getOrElse(
        report.errorAndAbort(
          s"EffectRequested metadata for ${sym.name} needs an io.circe.Encoder[${sym.name}] in scope. " +
            s"Add `derives MarcelCodec` to the case class (which also satisfies Decoder)."
        )
      )

    val decoderExpr: Expr[io.circe.Decoder[E]] = Expr
      .summon[io.circe.Decoder[E]]
      .getOrElse(
        report.errorAndAbort(
          s"EffectRequested metadata for ${sym.name} needs an io.circe.Decoder[${sym.name}] in scope. " +
            s"Add `derives MarcelCodec` to the case class (see Encoder error above for why)."
        )
      )

    val extractContextExpr = ContextRefMacro.extractor[E]
    val effectTypeExpr: Expr[String] = Expr(effectTypeStr)
    val prepared = preparedCodecExpr.getOrElse('{ None })
    val (knownErrorEncoder, knownErrorDecoder) = knownErrorCodec[E]

    '{
      val enc = $encoderExpr
      val dec = $decoderExpr
      EffectRequestedMeta.fromMacro[E](
        effectType = $effectTypeExpr,
        deliveryMode = $deliveryMode,
        dataMode = $dataMode,
        preparedCodec = $prepared,
        extractContext = $extractContextExpr,
        encoder = enc,
        decoder = dec,
        knownErrorEncoder = $knownErrorEncoder,
        knownErrorDecoder = $knownErrorDecoder
      )
    }

  private def knownErrorCodec[E <: EffectRequested[?]: Type](using
      q: Quotes
  ): (
      Expr[io.circe.Encoder[EffectRequested.ErrorOf[E]]],
      Expr[io.circe.Decoder[EffectRequested.ErrorOf[E]]]
  ) =
    import q.reflect.*
    val requested = TypeRepr.of[E]
    val knownError = requested.baseType(TypeRepr.of[EffectRequested[?]].typeSymbol) match
      case AppliedType(_, List(error)) => error
      case other =>
        report.errorAndAbort(s"${requested.show} does not extend EffectRequested[Err]: $other")
    KnownErrorType.problem(knownError).foreach { problem =>
      report.errorAndAbort(
        s"""EffectRequested[${knownError.show(using
            Printer.TypeReprShortCode
          )}] on ${requested.typeSymbol.name}: the known error
           |type must be a closed type you declare. $problem
           |
           |${KnownErrorType.fix}
           |""".stripMargin
      )
    }
    if knownError.dealias =:= TypeRepr.of[Nothing] then
      (
        '{ KnownErrorCodecs.noKnownErrorEncoder }
          .asExprOf[io.circe.Encoder[EffectRequested.ErrorOf[E]]],
        '{ KnownErrorCodecs.noKnownErrorDecoder }
          .asExprOf[io.circe.Decoder[EffectRequested.ErrorOf[E]]]
      )
    else
      knownError.asType match
        case '[error] =>
          (
            Expr
              .summon[io.circe.Encoder[error]]
              .get
              .asExprOf[io.circe.Encoder[EffectRequested.ErrorOf[E]]],
            Expr
              .summon[io.circe.Decoder[error]]
              .get
              .asExprOf[io.circe.Decoder[EffectRequested.ErrorOf[E]]]
          )
