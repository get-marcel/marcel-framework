package marcel.test

import marcel.core.FrameworkErrors

import scala.quoted.*

object FrameworkErrorCodes:
  inline def all: List[String] = ${ allImpl }

  private def allImpl(using Quotes): Expr[List[String]] =
    import quotes.reflect.*
    val codes = TypeRepr.of[FrameworkErrors.type]
    Expr(codes.typeSymbol.declaredFields.map(codes.memberType(_)).collect {
      case ConstantType(StringConstant(code)) => code
    })
