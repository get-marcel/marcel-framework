package marcel.effects

import scala.quoted.*

private[marcel] object KnownErrorType:

  private val libraryPackages = List("scala.", "java.", "javax.", "io.circe.")

  def problem(using q: Quotes)(err: q.reflect.TypeRepr): Option[String] =
    import q.reflect.*
    val widened = err.dealias.widen
    val symbol = widened.typeSymbol
    val shown = err.show(using Printer.TypeReprShortCode)
    val isLibraryType = libraryPackages.exists(symbol.fullName.startsWith)
    if widened =:= TypeRepr.of[Nothing] then None
    else if isLibraryType then
      Some(
        s"`$shown` is a library type: a string, a primitive or raw JSON gives the app " +
          "nothing to match on, and a refusal it cannot tell apart cannot become a state the " +
          "person sees."
      )
    else if !symbol.flags.is(Flags.Sealed) then
      Some(s"`$shown` is not closed: declare it as an enum or a sealed trait.")
    else
      val hasCodec = widened.asType match
        case '[e] =>
          Expr.summon[io.circe.Encoder[e]].nonEmpty && Expr.summon[io.circe.Decoder[e]].nonEmpty
      Option.unless(hasCodec)(
        s"`$shown` has no codec: the framework persists a known error, so add " +
          "`derives MarcelCodec`."
      )

  val fix: String =
    """|  Fix: declare the errors the app treats differently, plus a catch-all that keeps the
       |  provider's own code:
       |
       |      enum NotifierError derives MarcelCodec:
       |        case RecipientUnreachable
       |        case Other(code: String)
       |
       |  Use `Nothing` when the port has no known errors.""".stripMargin

private[marcel] object KnownErrorCodecs:
  val noKnownErrorEncoder: io.circe.Encoder[Nothing] = io.circe.Encoder.instance(nothing => nothing)
  val noKnownErrorDecoder: io.circe.Decoder[Nothing] =
    io.circe.Decoder.failedWithMessage("this effect declares no known errors")
