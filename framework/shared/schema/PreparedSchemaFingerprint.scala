package marcel.schema

import scala.quoted.*
import scala.util.hashing.MurmurHash3

/** Compile-time structural fingerprint for persisted prepared payloads.
  *
  * The canonical form uses stable symbol names plus product field names/shapes and sealed children;
  * it does not depend on `Type.show`, whose rendering can change across compiler releases.
  */
private[marcel] object PreparedSchemaFingerprint:

  def of[A: Type](using quotes: Quotes): String =
    val canonical = shape[A]
    val high = MurmurHash3.stringHash(canonical, 0x6d2b79f5)
    val low = MurmurHash3.stringHash(canonical, 0x1b873593)
    f"prepared-v1:${high.toLong & 0xffffffffL}%08x${low.toLong & 0xffffffffL}%08x"

  private[marcel] inline def compileTimeShapeOf[A]: String = ${ shapeExpr[A] }

  private def shapeExpr[A: Type](using Quotes): Expr[String] = Expr(shape[A])

  private def shape[A: Type](using quotes: Quotes): String =
    import quotes.reflect.*

    def symbolName(symbol: Symbol): String =
      if symbol == Symbol.noSymbol then "<anonymous>" else symbol.fullName

    def canonical(tpe: TypeRepr, visiting: Set[Symbol]): String =
      val current = tpe.dealias
      val symbol = current.typeSymbol

      if symbol != Symbol.noSymbol && visiting(symbol) then s"ref:${symbol.fullName}"
      else
        current match
          case AppliedType(constructor, arguments) if !symbol.flags.is(Flags.Case) =>
            val args = arguments.map(canonical(_, visiting)).mkString(",")
            s"applied:${symbolName(constructor.typeSymbol)}[$args]"
          case ConstantType(constant) => s"constant:${constant.show}"
          case AndType(left, right) =>
            s"and(${canonical(left, visiting)},${canonical(right, visiting)})"
          case OrType(left, right) =>
            s"or(${canonical(left, visiting)},${canonical(right, visiting)})"
          case _ if symbol != Symbol.noSymbol && symbol.flags.is(Flags.Case) =>
            val fields = symbol.caseFields
              .map(field =>
                s"${field.name}:${canonical(current.memberType(field), visiting + symbol)}"
              )
              .sorted
              .mkString(",")
            s"product:${symbol.fullName}{$fields}"
          case _ if symbol != Symbol.noSymbol && symbol.flags.is(Flags.Sealed) =>
            val children = symbol.children
              .map { child =>
                child.tree match
                  case definition: ClassDef =>
                    canonical(definition.symbol.typeRef, visiting + symbol)
                  case _ => s"case:${child.fullName}"
              }
              .sorted
              .mkString(",")
            s"sum:${symbol.fullName}[$children]"
          case _ => s"type:${symbolName(symbol)}"

    canonical(TypeRepr.of[A], Set.empty)
