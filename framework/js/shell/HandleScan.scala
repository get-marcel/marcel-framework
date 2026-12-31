package marcel.shell

import marcel.core.*
import marcel.page.*
import marcel.i18n.Message
import io.circe.Decoder

import scala.compiletime.{constValue, erasedValue, summonFrom}
import scala.deriving.Mirror

private[marcel] enum HandleEvent:
  case Confirm(reqId: ClientReqId)
  case Recovering(reqId: ClientReqId, phase: CommandRecoveryPhase)
  case Reject(reqId: ClientReqId, errors: List[OperationError])
  // Consumers render this Message with their own catalog.
  case Fail(reqId: ClientReqId, message: Message)

private[marcel] object HandleEvent:
  def applyToForm[S, C, A](
      h: CommandFormHandle[S, C, A],
      e: HandleEvent
  ): CommandFormHandle[S, C, A] = e match
    case HandleEvent.Confirm(reqId) => h.confirm(reqId)
    case HandleEvent.Recovering(reqId, phase) => h.recovering(reqId, phase)
    case HandleEvent.Reject(reqId, errors) => h.reject(reqId, errors)
    case HandleEvent.Fail(reqId, message) => h.fail(reqId, message = message)

  def applyToAction[S, C, A](
      h: ActionHandle[S, C, A],
      e: HandleEvent
  ): ActionHandle[S, C, A] = e match
    case HandleEvent.Confirm(reqId) => h.confirm(reqId)
    case HandleEvent.Recovering(reqId, phase) => h.recovering(reqId, phase)
    case HandleEvent.Reject(reqId, errors) => h.reject(reqId, errors)
    case HandleEvent.Fail(reqId, message) => h.fail(reqId, message)

  def applyToQuery[S, C, A, R](
      h: QueryHandle[S, C, A, R],
      e: HandleEvent
  ): QueryHandle[S, C, A, R] = e match
    case HandleEvent.Reject(reqId, errors) => h.reject(reqId, errors)
    case HandleEvent.Fail(reqId, message) => h.fail(reqId, message)
    case HandleEvent.Confirm(_) | HandleEvent.Recovering(_, _) => h

private[marcel] enum CommandOwnership:
  case Active, Retained

/** Applies lifecycle events to handles in a page model. */
trait HandleScan[T]:
  def transform(t: T, e: HandleEvent): T
  def bindQuery(t: T, reqId: ClientReqId): Option[BoundQuery[T]]
  private[marcel] def commandOwnership(t: T, reqId: ClientReqId): Option[CommandOwnership] = None
  private[marcel] def openEditConflicts(t: T): List[ClientReqId] = Nil

private[marcel] trait BoundQuery[Page]:
  type Result
  def decoder: Decoder[Result]
  def resolve(page: Page, result: Result): Page

object HandleScan:

  inline def derived[Page](using m: Mirror.SumOf[Page]): HandleScan[Page] =
    checkCases[m.MirroredElemTypes, m.MirroredElemLabels](constValue[m.MirroredLabel])
    sumScan(m, summonCaseScans[m.MirroredElemTypes].toArray)

  private inline def summonCaseScans[T <: Tuple]: List[HandleScan[?]] =
    inline erasedValue[T] match
      case _: EmptyTuple => Nil
      case _: (h *: t) => productScan[h](depth = 2) :: summonCaseScans[t]

  private inline def productScan[T](inline depth: Int): HandleScan[T] =
    summonFrom {
      case pm: Mirror.ProductOf[T] =>
        productScanOf(pm, fieldScansOf[pm.MirroredElemTypes](depth - 1).toArray)
      case _ =>
        identityScan[T]
    }

  private inline def fieldScansOf[T <: Tuple](inline depth: Int): List[HandleScan[?]] =
    inline erasedValue[T] match
      case _: EmptyTuple => Nil
      case _: (h *: t) => fieldScan[h](depth) :: fieldScansOf[t](depth)

  private inline def fieldScan[T](inline depth: Int): HandleScan[T] =
    inline erasedValue[T] match
      case _: CommandFormHandle[?, ?, ?] => FormScan.asInstanceOf[HandleScan[T]]
      case _: ActionHandle[?, ?, ?] => ActionScan.asInstanceOf[HandleScan[T]]
      case _: QueryHandle[s, c, a, r] => queryScan[s, c, a, r].asInstanceOf[HandleScan[T]]
      case _ =>
        inline if depth > 0 then productScan[T](depth)
        else identityScan[T]

  private inline val ReachExplanation =
    " is out of the lifecycle scan's reach — confirm/reject/transport-failure events would " +
      "silently never arrive (the button stays pending forever and rejection errors are never " +
      "shown). Declare handles as direct fields of the page case or of its Model (depth ≤ 2) — " +
      "never inside Option, collections, or nested case classes/enums."

  private inline val MaxCheckDepth = 8

  private inline def checkCases[Ts <: Tuple, Ls <: Tuple](inline pageName: String): Unit =
    inline erasedValue[(Ts, Ls)] match
      case _: (EmptyTuple, EmptyTuple) => ()
      case _: (h *: ts, l *: ls) =>
        checkCase[h](pageName + "." + constValue[l & String])
        checkCases[ts, ls](pageName)

  private inline def checkCase[T](inline path: String): Unit =
    summonFrom {
      case pm: Mirror.ProductOf[T] =>
        checkFields[pm.MirroredElemTypes, pm.MirroredElemLabels](path, 0, true)
      case _ => ()
    }

  private inline def checkFields[Ts <: Tuple, Ls <: Tuple](
      inline path: String,
      inline depth: Int,
      inline reachable: Boolean
  ): Unit =
    inline erasedValue[(Ts, Ls)] match
      case _: (EmptyTuple, EmptyTuple) => ()
      case _: (h *: ts, l *: ls) =>
        checkField[h](path + "." + constValue[l & String], depth + 1, reachable && depth + 1 <= 2)
        checkFields[ts, ls](path, depth, reachable)

  private inline def checkField[T](
      inline path: String,
      inline depth: Int,
      inline reachable: Boolean
  ): Unit =
    inline if depth > MaxCheckDepth then ()
    else
      inline erasedValue[T] match
        case _: CommandFormHandle[?, ?, ?] =>
          inline if !reachable then
            scala.compiletime.error("HandleScan: CommandFormHandle at " + path + ReachExplanation)
        case _: ActionHandle[?, ?, ?] =>
          inline if !reachable then
            scala.compiletime.error("HandleScan: ActionHandle at " + path + ReachExplanation)
        case _: QueryHandle[?, ?, ?, ?] =>
          inline if !reachable then
            scala.compiletime.error("HandleScan: QueryHandle at " + path + ReachExplanation)
        case _: Option[t] =>
          checkField[t](path + "[…]", depth + 1, false)
        case _: Iterable[t] =>
          checkField[t](path + "[…]", depth + 1, false)
        // Arrays are neither Iterable nor Mirror products.
        case _: Array[t] =>
          checkField[t](path + "[…]", depth + 1, false)
        case _ =>
          summonFrom {
            case pm: Mirror.ProductOf[T] =>
              checkFields[pm.MirroredElemTypes, pm.MirroredElemLabels](path, depth, reachable)
            case sm: Mirror.SumOf[T] =>
              // Handles inside nested sums are unreachable to the runtime scan.
              checkSumCases[sm.MirroredElemTypes, sm.MirroredElemLabels](path, depth)
            case _ => ()
          }

  private inline def checkSumCases[Ts <: Tuple, Ls <: Tuple](
      inline path: String,
      inline depth: Int
  ): Unit =
    inline erasedValue[(Ts, Ls)] match
      case _: (EmptyTuple, EmptyTuple) => ()
      case _: (h *: ts, l *: ls) =>
        checkSumCase[h](path + "→" + constValue[l & String], depth)
        checkSumCases[ts, ls](path, depth)

  private inline def checkSumCase[T](inline path: String, inline depth: Int): Unit =
    summonFrom {
      case pm: Mirror.ProductOf[T] =>
        checkFields[pm.MirroredElemTypes, pm.MirroredElemLabels](path, depth, false)
      case _ => ()
    }

  private def sumScan[Page](m: Mirror.SumOf[Page], caseScans: Array[HandleScan[?]]) =
    new HandleScan[Page]:
      override private[marcel] def commandOwnership(
          page: Page,
          reqId: ClientReqId
      ): Option[CommandOwnership] =
        caseScans(m.ordinal(page)).asInstanceOf[HandleScan[Page]].commandOwnership(page, reqId)

      override private[marcel] def openEditConflicts(page: Page): List[ClientReqId] =
        caseScans(m.ordinal(page)).asInstanceOf[HandleScan[Page]].openEditConflicts(page)

      def transform(page: Page, e: HandleEvent): Page =
        caseScans(m.ordinal(page)).asInstanceOf[HandleScan[Page]].transform(page, e)

      def bindQuery(page: Page, reqId: ClientReqId): Option[BoundQuery[Page]] =
        val ordinal = m.ordinal(page)
        caseScans(ordinal)
          .asInstanceOf[HandleScan[Page]]
          .bindQuery(page, reqId)
          .map { child =>
            new BoundQuery[Page]:
              type Result = child.Result
              val decoder: Decoder[Result] = child.decoder
              def resolve(current: Page, result: Result): Page =
                if m.ordinal(current) == ordinal then child.resolve(current, result) else current
          }

  private def productScanOf[T](pm: Mirror.ProductOf[T], fieldScans: Array[HandleScan[?]]) =
    new HandleScan[T]:
      override private[marcel] def commandOwnership(
          t: T,
          reqId: ClientReqId
      ): Option[CommandOwnership] =
        val product = t.asInstanceOf[Product]
        fieldScans.indices.iterator
          .flatMap(index =>
            fieldScans(index)
              .asInstanceOf[HandleScan[Any]]
              .commandOwnership(product.productElement(index), reqId)
          )
          .nextOption()

      override private[marcel] def openEditConflicts(t: T): List[ClientReqId] =
        val product = t.asInstanceOf[Product]
        fieldScans.indices.iterator
          .flatMap(index =>
            fieldScans(index)
              .asInstanceOf[HandleScan[Any]]
              .openEditConflicts(product.productElement(index))
          )
          .toList

      def transform(t: T, e: HandleEvent): T =
        if fieldScans.isEmpty then t
        else
          val product = t.asInstanceOf[Product]
          var changed = false
          val updated = new Array[Any](product.productArity)
          var i = 0
          while i < product.productArity do
            val before = product.productElement(i)
            val after = fieldScans(i).asInstanceOf[HandleScan[Any]].transform(before, e)
            updated(i) = after
            if !(before.asInstanceOf[AnyRef] eq after.asInstanceOf[AnyRef]) then changed = true
            i += 1
          if !changed then t
          else pm.fromProduct(Tuple.fromArray(updated))

      def bindQuery(t: T, reqId: ClientReqId): Option[BoundQuery[T]] =
        val product = t.asInstanceOf[Product]
        fieldScans.indices.iterator
          .flatMap { index =>
            fieldScans(index)
              .asInstanceOf[HandleScan[Any]]
              .bindQuery(product.productElement(index), reqId)
              .map(index -> _)
          }
          .take(1)
          .toList
          .headOption
          .map { case (index, child) =>
            new BoundQuery[T]:
              type Result = child.Result
              val decoder: Decoder[Result] = child.decoder
              def resolve(current: T, result: Result): T =
                val currentProduct = current.asInstanceOf[Product]
                val before = currentProduct.productElement(index)
                val after = child.resolve(before, result)
                if before.asInstanceOf[AnyRef] eq after.asInstanceOf[AnyRef] then current
                else
                  val updated = Array.tabulate[Any](currentProduct.productArity)(
                    currentProduct.productElement
                  )
                  updated(index) = after
                  pm.fromProduct(Tuple.fromArray(updated))
          }

  private object FormScan extends HandleScan[CommandFormHandle[Any, Any, Any]]:
    override private[marcel] def commandOwnership(
        h: CommandFormHandle[Any, Any, Any],
        reqId: ClientReqId
    ): Option[CommandOwnership] =
      Option.when(h.lastReqId.contains(reqId))(CommandOwnership.Active)

    override private[marcel] def openEditConflicts(
        h: CommandFormHandle[Any, Any, Any]
    ): List[ClientReqId] = h.openEditConflict.toList

    def transform(
        h: CommandFormHandle[Any, Any, Any],
        e: HandleEvent
    ): CommandFormHandle[Any, Any, Any] =
      HandleEvent.applyToForm(h, e)
    def bindQuery(
        h: CommandFormHandle[Any, Any, Any],
        reqId: ClientReqId
    ): Option[BoundQuery[CommandFormHandle[Any, Any, Any]]] = None

  private object ActionScan extends HandleScan[ActionHandle[Any, Any, Any]]:
    override private[marcel] def commandOwnership(
        h: ActionHandle[Any, Any, Any],
        reqId: ClientReqId
    ): Option[CommandOwnership] =
      if h.lastReqId.contains(reqId) then Some(CommandOwnership.Active)
      else Option.when(h.retains(reqId))(CommandOwnership.Retained)

    override private[marcel] def openEditConflicts(
        h: ActionHandle[Any, Any, Any]
    ): List[ClientReqId] = h.editConflict.toList

    def transform(h: ActionHandle[Any, Any, Any], e: HandleEvent): ActionHandle[Any, Any, Any] =
      HandleEvent.applyToAction(h, e)
    def bindQuery(
        h: ActionHandle[Any, Any, Any],
        reqId: ClientReqId
    ): Option[BoundQuery[ActionHandle[Any, Any, Any]]] = None

  private def queryScan[S, C, A, R]: HandleScan[QueryHandle[S, C, A, R]] =
    new HandleScan[QueryHandle[S, C, A, R]]:
      def transform(
          h: QueryHandle[S, C, A, R],
          e: HandleEvent
      ): QueryHandle[S, C, A, R] =
        HandleEvent.applyToQuery(h, e)
      def bindQuery(
          h: QueryHandle[S, C, A, R],
          reqId: ClientReqId
      ): Option[BoundQuery[QueryHandle[S, C, A, R]]] =
        Option.when(h.lastReqId.contains(reqId))(
          new BoundQuery[QueryHandle[S, C, A, R]]:
            type Result = R
            val decoder: Decoder[R] = h.resultDecoder
            def resolve(
                current: QueryHandle[S, C, A, R],
                result: R
            ): QueryHandle[S, C, A, R] = current.resolve(reqId, result)
        )

  private object IdentityScan extends HandleScan[Any]:
    def transform(t: Any, e: HandleEvent): Any = t
    def bindQuery(t: Any, reqId: ClientReqId): Option[BoundQuery[Any]] = None

  private def identityScan[T]: HandleScan[T] = IdentityScan.asInstanceOf[HandleScan[T]]
