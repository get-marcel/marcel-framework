package marcel.schema

import marcel.core.RefTo

import scala.quoted.*
import scala.util.boundary
import scala.util.hashing.MurmurHash3

/** Compile-time structural fingerprints.
  *
  * The canonical form uses stable symbol names plus product field names/shapes and sealed children;
  * it does not depend on `Type.show`, whose rendering can change across compiler releases.
  */
private[marcel] object SchemaFingerprint:

  def ofPrepared[A: Type](using Quotes): String =
    fingerprint("prepared-v1", shape[A](shouldEnterRefs = true))

  // An abstract type has one shape in every build, so it gives no fingerprint.
  def ofCommandArgs[A: Type](using Quotes): Option[String] = boundary:
    val canonical =
      shape[A](shouldEnterRefs = false, atAbstractType = () => boundary.break(None))
    Some(fingerprint("args-v1", canonical))

  private def fingerprint(version: String, canonical: String): String =
    val high = MurmurHash3.stringHash(canonical, 0x6d2b79f5)
    val low = MurmurHash3.stringHash(canonical, 0x1b873593)
    f"$version:${high.toLong & 0xffffffffL}%08x${low.toLong & 0xffffffffL}%08x"

  private[marcel] inline def compileTimeShapeOf[A]: String = ${ shapeExpr[A] }

  private def shapeExpr[A: Type](using Quotes): Expr[String] = Expr(
    shape[A](shouldEnterRefs = true)
  )

  private def shape[A: Type](
      shouldEnterRefs: Boolean,
      atAbstractType: () => Unit = () => ()
  )(using quotes: Quotes): String =
    import quotes.reflect.*

    val refTo = TypeRepr.of[RefTo].typeSymbol

    def symbolName(symbol: Symbol): String =
      if symbol == Symbol.noSymbol then "<anonymous>" else symbol.fullName

    def isAbstract(symbol: Symbol): Boolean =
      (symbol.isAbstractType || symbol.isTypeParam) && !symbol.flags.is(Flags.Opaque)

    def canonical(tpe: TypeRepr, visiting: Set[Symbol]): String =
      val current = tpe.dealias
      val symbol = current.typeSymbol

      if symbol != Symbol.noSymbol && visiting(symbol) then s"ref:${symbol.fullName}"
      else
        current match
          case AppliedType(constructor, List(entity))
              if !shouldEnterRefs && constructor.typeSymbol == refTo =>
            s"applied:${symbolName(refTo)}[${symbolName(entity.typeSymbol)}]"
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
          case _ =>
            if isAbstract(symbol) then atAbstractType()
            s"type:${symbolName(symbol)}"

    canonical(TypeRepr.of[A], Set.empty)
