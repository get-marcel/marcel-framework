package marcel.events

import marcel.macros.ContextRefMacro

import scala.quoted.*

object AppEventMacro:

  def deriveImpl[E <: AppEvent: Type](using q: Quotes): Expr[AppEventMeta[E]] =
    import q.reflect.*

    val tpe = TypeRepr.of[E]
    val sym = tpe.typeSymbol

    if !sym.flags.is(Flags.Case) then
      report.errorAndAbort(
        s"AppEvent.derived[E] requires a case class extending AppEvent, got: ${sym.name}"
      )

    val encoderExpr: Expr[io.circe.Encoder[E]] = Expr
      .summon[io.circe.Encoder[E]]
      .getOrElse(
        report.errorAndAbort(
          s"AppEvent.derived[${sym.name}] needs an io.circe.Encoder[${sym.name}] in scope. " +
            s"Add `derives MarcelCodec` to the case class."
        )
      )

    val decoderExpr: Expr[io.circe.Decoder[E]] = Expr
      .summon[io.circe.Decoder[E]]
      .getOrElse(
        report.errorAndAbort(
          s"AppEvent.derived[${sym.name}] needs an io.circe.Decoder[${sym.name}] in scope. " +
            s"Add `derives MarcelCodec` to the case class."
        )
      )

    val extractContextExpr = ContextRefMacro.extractor[E]
    val eventTypeExpr: Expr[String] = Expr(sym.name)

    '{
      val enc = $encoderExpr
      val dec = $decoderExpr
      new AppEventMeta[E](
        eventType = $eventTypeExpr,
        extractContext = $extractContextExpr,
        encoder = enc,
        decoder = dec
      )
    }
