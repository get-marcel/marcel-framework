package marcel.schema

import marcel.core.RefTo

import scala.quoted.*
import scala.util.boundary
import scala.util.hashing.MurmurHash3

/** Compile-time structural fingerprints. */
private[marcel] object SchemaFingerprint:

  def ofPrepared[A: Type](using Quotes): String =
    fingerprint("prepared-v1", preparedShape[A])

  def ofCommandArgs[A: Type](using Quotes): Option[String] =
    commandArgsShape[A].map(fingerprint("args-v1", _))

  private def fingerprint(version: String, canonical: String): String =
    val high = MurmurHash3.stringHash(canonical, 0x6d2b79f5)
    val low = MurmurHash3.stringHash(canonical, 0x1b873593)
    f"$version:${high.toLong & 0xffffffffL}%08x${low.toLong & 0xffffffffL}%08x"

  private[marcel] inline def compileTimeShapeOf[A]: String = ${ shapeExpr[A] }

  private def shapeExpr[A: Type](using Quotes): Expr[String] = Expr(preparedShape[A])

  private[marcel] inline def compileTimeArgsShapeOf[A]: Option[String] = ${ argsShapeExpr[A] }

  private def argsShapeExpr[A: Type](using Quotes): Expr[Option[String]] =
    Expr(commandArgsShape[A])

  private def preparedShape[A: Type](using Quotes): String =
    CanonicalShape(Purpose.Prepared).of[A]

  // An abstract type has one shape in every build, so it gives no shape.
  private def commandArgsShape[A: Type](using Quotes): Option[String] = boundary:
    Some(CanonicalShape(Purpose.CommandArgs(() => boundary.break(None))).of[A])

  private enum Purpose:
    // Apps have these fingerprints in their logs, so this shape cannot change.
    case Prepared
    case CommandArgs(onAbstractType: () => Nothing)

  // Symbol names are stable, while `Type.show` varies by compiler release.
  private final class CanonicalShape(purpose: Purpose)(using val quotes: Quotes):
    import quotes.reflect.*

    def of[A: Type]: String = canonical(TypeRepr.of[A], Set.empty)

    private def canonical(tpe: TypeRepr, visiting: Set[Symbol]): String =
      val current = tpe.dealias
      val symbol = current.typeSymbol
      if visiting(symbol) then s"ref:${symbol.fullName}"
      else
        current match
          case AppliedType(constructor, arguments) if !symbol.flags.is(Flags.Case) =>
            applied(constructor.typeSymbol, arguments, visiting)
          case ConstantType(constant) => s"constant:${constant.show}"
          case AndType(left, right) =>
            s"and(${canonical(left, visiting)},${canonical(right, visiting)})"
          case OrType(left, right) =>
            s"or(${canonical(left, visiting)},${canonical(right, visiting)})"
          case _ if symbol.flags.is(Flags.Case) => product(current, symbol, visiting)
          case _ if symbol.flags.is(Flags.Sealed) => sum(symbol, visiting)
          case _ => named(symbol, visiting)

    private def applied(
        constructor: Symbol,
        arguments: List[TypeRepr],
        visiting: Set[Symbol]
    ): String =
      def shape(argument: TypeRepr => String) =
        s"applied:${symbolName(constructor)}[${arguments.map(argument).mkString(",")}]"
      purpose match
        case Purpose.Prepared => shape(canonical(_, visiting))
        // A reference holds an id, so the fields of its entity do not count.
        case Purpose.CommandArgs(_) if constructor == TypeRepr.of[RefTo].typeSymbol =>
          shape(entity => symbolName(entity.typeSymbol))
        case Purpose.CommandArgs(_) if isSumOutsideStandardLibrary(constructor) =>
          shape(canonical(_, visiting)) + sum(constructor, visiting)
        case Purpose.CommandArgs(_) => shape(canonical(_, visiting))

    private def isSumOutsideStandardLibrary(symbol: Symbol): Boolean =
      symbol.flags.is(Flags.Sealed) && !symbol.fullName.startsWith("scala.")

    private def product(tpe: TypeRepr, symbol: Symbol, visiting: Set[Symbol]): String =
      val fields = symbol.caseFields
        .map(field => s"${field.name}:${canonical(tpe.memberType(field), visiting + symbol)}")
        .sorted
        .mkString(",")
      s"product:${symbol.fullName}{$fields}"

    private def sum(symbol: Symbol, visiting: Set[Symbol]): String =
      val children = symbol.children
        .map { child =>
          child.tree match
            case definition: ClassDef => canonical(definition.symbol.typeRef, visiting + symbol)
            case _ => s"case:${child.fullName}"
        }
        .sorted
        .mkString(",")
      s"sum:${symbol.fullName}[$children]"

    private def named(symbol: Symbol, visiting: Set[Symbol]): String =
      purpose match
        // A case of a generic sum names its own parameter, whose argument is known.
        case Purpose.CommandArgs(onAbstractType) if isAbstract(symbol) && !visiting(symbol.owner) =>
          onAbstractType()
        case _ => s"type:${symbolName(symbol)}"

    private def isAbstract(symbol: Symbol): Boolean =
      (symbol.isAbstractType || symbol.isTypeParam) && !symbol.flags.is(Flags.Opaque)

    private def symbolName(symbol: Symbol): String =
      if symbol == Symbol.noSymbol then "<anonymous>" else symbol.fullName
