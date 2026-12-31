package marcel.shell

import marcel.page.{ActionHandle, CommandFormHandle, QueryHandle}

import scala.collection.mutable
import scala.deriving.Mirror
import scala.quoted.*

// Recursive inline methods would count every field against -Xmax-inlines.
object HandleScanMacro:

  // The runtime scan reads a page case's fields and those of its products.
  private val ReachableDepth = 2
  private val MaxCheckDepth = 8

  private enum HandleKind(val typeName: String):
    case CommandForm extends HandleKind("CommandFormHandle")
    case Action extends HandleKind("ActionHandle")
    case Query extends HandleKind("QueryHandle")

  def derivedImpl[Page: Type](mirror: Expr[Mirror.SumOf[Page]])(using
      Quotes
  ): Expr[HandleScan[Page]] =
    import quotes.reflect.*

    val pageName = TypeRepr.of[Page].typeSymbol.name
    // The mirror passed in has lost the types of its cases.
    val cases = Expr
      .summon[Mirror.SumOf[Page]]
      .map(elementsOf)
      .getOrElse(report.errorAndAbort(s"HandleScan: $pageName must be an enum or a sealed type."))
    ReachCheck().refuseUnreachable(pageName, cases)
    sumScan(mirror, cases)

  private def sumScan[T: Type](mirror: Expr[Mirror.SumOf[T]], cases: List[(String, Type[?])])(using
      Quotes
  ): Expr[HandleScan[T]] =
    val caseScans = cases.map { (_, pageCaseType) =>
      pageCaseType match
        case '[pageCase] => caseScan[pageCase]
    }
    '{ HandleScan.sumScan[T]($mirror, Array[HandleScan[?]](${ Varargs(caseScans) }*)) }

  /** A page case is a product, or a sealed type that groups more page cases. */
  private def caseScan[T: Type](using Quotes): Expr[HandleScan[T]] =
    Expr.summon[Mirror.SumOf[T]] match
      case Some(group) => sumScan(group, elementsOf(group))
      case None => productScan[T](ReachableDepth).getOrElse('{ HandleScan.identityScan[T] })

  /** None when no field of `T` within `depth` levels is a handle. */
  private def productScan[T: Type](depth: Int)(using Quotes): Option[Expr[HandleScan[T]]] =
    Expr.summon[Mirror.ProductOf[T]].flatMap { product =>
      val fieldScans = elementsOf(product).map { (_, fieldType) =>
        fieldType match
          case '[field] =>
            fieldScan[field](depth - 1).toRight('{ HandleScan.identityScan[field] })
      }
      Option.when(fieldScans.exists(_.isRight)) {
        val scans = Varargs(fieldScans.map(_.merge))
        '{ HandleScan.productScanOf[T]($product, Array[HandleScan[?]]($scans*)) }
      }
    }

  private def fieldScan[T: Type](depth: Int)(using Quotes): Option[Expr[HandleScan[T]]] =
    handleKindOf[T] match
      case Some(HandleKind.CommandForm) =>
        Some('{ HandleScan.FormScan.asInstanceOf[HandleScan[T]] })
      case Some(HandleKind.Action) => Some('{ HandleScan.ActionScan.asInstanceOf[HandleScan[T]] })
      case Some(HandleKind.Query) =>
        Some('{ HandleScan.queryScan[Any, Any, Any, Any].asInstanceOf[HandleScan[T]] })
      case None if depth > 0 => productScan[T](depth)
      case None => None

  private def handleKindOf[T: Type](using Quotes): Option[HandleKind] =
    Type.of[T] match
      // `Nothing`, the element of an empty collection, conforms to every handle.
      case '[Nothing] => None
      case '[CommandFormHandle[?, ?, ?]] => Some(HandleKind.CommandForm)
      case '[ActionHandle[?, ?, ?]] => Some(HandleKind.Action)
      case '[QueryHandle[?, ?, ?, ?]] => Some(HandleKind.Query)
      case _ => None

  private def elementsOf(mirror: Expr[Mirror])(using Quotes): List[(String, Type[?])] =
    mirror match
      case '{
            type labels <: Tuple
            type types <: Tuple
            $_ : Mirror { type MirroredElemLabels = labels; type MirroredElemTypes = types }
          } =>
        labelsOf[labels].zip(typesOf[types])
      case other => abortUnreadable(other.show)

  private def labelsOf[Labels: Type](using Quotes): List[String] =
    import quotes.reflect.*
    typesOf[Labels].map { case '[label] =>
      TypeRepr.of[label] match
        case ConstantType(StringConstant(name)) => name
        case other => abortUnreadable(other.show)
    }

  private def typesOf[Types: Type](using Quotes): List[Type[?]] =
    Type.of[Types] match
      case '[EmptyTuple] => Nil
      case '[head *: tail] => Type.of[head] :: typesOf[tail]
      case _ => abortUnreadable(Type.show[Types])

  private def abortUnreadable(description: String)(using Quotes): Nothing =
    quotes.reflect.report.errorAndAbort(s"HandleScan: cannot read the fields of $description.")

  private final class ReachCheck(using quotes: Quotes):
    import quotes.reflect.*

    // Entity types repeat across a page model; a deeper visit finds nothing new.
    private val shallowestUnreachableDepth = mutable.Map.empty[TypeRepr, Int]

    def refuseUnreachable(path: String, cases: List[(String, Type[?])]): Unit =
      cases.foreach { (label, pageCaseType) =>
        val casePath = s"$path.$label"
        pageCaseType match
          case '[pageCase] =>
            Expr.summon[Mirror.SumOf[pageCase]] match
              case Some(group) => refuseUnreachable(casePath, elementsOf(group))
              case None => checkProduct[pageCase](casePath, depth = 0, isReachable = true)
      }

    private def checkProduct[T: Type](path: String, depth: Int, isReachable: Boolean): Unit =
      Expr.summon[Mirror.ProductOf[T]].foreach(checkFields(_, path, depth, isReachable))

    private def checkElements[T: Type](path: String, depth: Int, isReachable: Boolean): Unit =
      Expr.summon[Mirror.Of[T]].foreach {
        case '{ $sum: Mirror.SumOf[T] } =>
          elementsOf(sum).foreach { (label, sumCaseType) =>
            sumCaseType match
              case '[sumCase] =>
                checkProduct[sumCase](s"$path→$label", depth, isReachable = false)
          }
        case product => checkFields(product, path, depth, isReachable)
      }

    private def checkFields(
        product: Expr[Mirror],
        path: String,
        depth: Int,
        isReachable: Boolean
    ): Unit =
      val fieldDepth = depth + 1
      elementsOf(product).foreach { (label, fieldType) =>
        val isFieldReachable = isReachable && fieldDepth <= ReachableDepth
        fieldType match
          case '[field] => checkField[field](s"$path.$label", fieldDepth, isFieldReachable)
      }

    private def checkField[T: Type](path: String, depth: Int, isReachable: Boolean): Unit =
      val fieldType = TypeRepr.of[T].dealias
      val wasChecked =
        !isReachable && shallowestUnreachableDepth.get(fieldType).exists(_ <= depth)
      if depth <= MaxCheckDepth && !wasChecked then
        if !isReachable then shallowestUnreachableDepth.update(fieldType, depth)
        handleKindOf[T] match
          case Some(kind) => if !isReachable then refuse(kind, path)
          case None =>
            Type.of[T] match
              case '[Option[element]] => checkElement[element](path, depth)
              case '[Iterable[element]] => checkElement[element](path, depth)
              // Arrays are neither Iterable nor Mirror products.
              case '[Array[element]] => checkElement[element](path, depth)
              case _ => checkElements[T](path, depth, isReachable)

    private def checkElement[T: Type](path: String, depth: Int): Unit =
      checkField[T](s"$path[…]", depth + 1, isReachable = false)

    private def refuse(kind: HandleKind, path: String): Unit =
      report.errorAndAbort(
        s"HandleScan: ${kind.typeName} at $path is out of the lifecycle scan's reach — " +
          "confirm/reject/transport-failure events would silently never arrive (the button stays " +
          "pending forever and rejection errors are never shown). Declare handles as direct " +
          "fields of the page case or of its Model (depth ≤ 2) — never inside Option, " +
          "collections, or nested case classes/enums."
      )
