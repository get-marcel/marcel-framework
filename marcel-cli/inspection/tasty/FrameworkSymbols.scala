package marcel.cli.inspection.tasty

import scala.quoted.Quotes

/** The framework's markers and the tuple types, resolved once per read. */
private[cli] final class FrameworkSymbols[Q <: Quotes & Singleton](using val quotes: Q):
  import quotes.reflect.*

  // A marker missing from this platform's classpath resolves to nothing.
  private lazy val resolved: Map[FrameworkMarker, Symbol] =
    FrameworkMarker.values.toList.flatMap(marker => resolve(marker).map(marker -> _)).toMap

  /** Whether `symbol` is one of the markers' classes itself. */
  def isAnyMarkerClass(symbol: Symbol, markers: Set[FrameworkMarker]): Boolean =
    classesOf(markers).contains(symbol)

  def isClassDerivedFromAny(symbol: Symbol, markers: Set[FrameworkMarker]): Boolean =
    symbol.exists && isTypeConformingToAny(symbol.typeRef, markers)

  /** The marker as a base type of `symbol`, with the arguments it gives. */
  def baseType(symbol: Symbol, marker: FrameworkMarker): Option[TypeRepr] =
    resolved
      .get(marker)
      .filter(base => symbol.exists && symbol.typeRef.derivesFrom(base))
      .map(base => symbol.typeRef.baseType(base))

  /** Whether the dealiased type is one of the markers, with any arguments. */
  def isTypeOfAnyMarker(repr: TypeRepr, markers: Set[FrameworkMarker]): Boolean =
    isAnyMarkerClass(repr.dealias.typeSymbol, markers)

  /** Whether the dealiased type has one of the markers as a base class. */
  def isTypeConformingToAny(repr: TypeRepr, markers: Set[FrameworkMarker]): Boolean =
    val baseClasses = repr.dealias.baseClasses.toSet
    classesOf(markers).exists(baseClasses)

  private def classesOf(markers: Set[FrameworkMarker]): Set[Symbol] =
    markers.flatMap(resolved.get)

  private lazy val namedTuple: Symbol =
    Symbol.requiredModule("scala.NamedTuple").moduleClass.typeMember("NamedTuple")

  private lazy val tupleCons: Symbol = Symbol.requiredClass("scala.*:")

  private lazy val tupleClasses: Set[Symbol] = (1 to 22).map(defn.TupleClass).toSet

  def isNamedTuple(symbol: Symbol): Boolean = symbol == namedTuple

  /** Each label of a named tuple with its element type; empty for any other type. */
  def namedTupleElements(repr: TypeRepr): List[(String, TypeRepr)] = repr.dealias match
    case AppliedType(constructor, List(labels, values)) if isNamedTuple(constructor.typeSymbol) =>
      tupleElements(labels).map(_.dealias).zip(tupleElements(values)).collect {
        case (ConstantType(StringConstant(label)), element) => label -> element
      }
    case _ => Nil

  private def tupleElements(repr: TypeRepr): List[TypeRepr] = repr.dealias match
    case AppliedType(constructor, List(head, tail)) if constructor.typeSymbol == tupleCons =>
      head :: tupleElements(tail)
    case AppliedType(constructor, arguments) if tupleClasses(constructor.typeSymbol) => arguments
    case _ => Nil

  // Walk declarations: a lookup by full name stubs a class that is missing.
  private def resolve(marker: FrameworkMarker): Option[Symbol] =
    val segments = marker.fullName.split('.').toList
    segments.init
      .foldLeft(Option(defn.RootClass)) { (owner, segment) =>
        owner
          .flatMap(_.declarations.find(symbol => symbol.isPackageDef && symbol.name == segment))
          .map(_.moduleClass)
      }
      .map(_.typeMember(segments.last))
      .filter(symbol => symbol.exists && symbol.isClassDef)
