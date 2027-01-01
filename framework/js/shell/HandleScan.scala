package marcel.shell

import marcel.core.*
import marcel.entity.ComparedArguments
import marcel.page.*
import marcel.i18n.Message
import io.circe.Decoder

import scala.deriving.Mirror

private[marcel] enum HandleEvent:
  case Confirm(reqId: ClientReqId, compared: Option[ComparedArguments] = None)
  case Recovering(reqId: ClientReqId, phase: CommandRecoveryPhase)
  case Reject(reqId: ClientReqId, errors: List[OperationError], isOutdatedPage: Boolean = false)
  // Consumers render this Message with their own catalog.
  case Fail(reqId: ClientReqId, message: Message)
  case Shown(position: EventId)
  // The page drew `refusal` without showing `fields`.
  case Unshown(refusal: FieldRefusal, fields: Set[String])

private[marcel] object HandleEvent:
  def applyToForm[S, C, A](
      h: CommandFormHandle[S, C, A],
      e: HandleEvent
  ): CommandFormHandle[S, C, A] = e match
    case HandleEvent.Confirm(reqId, compared) => h.confirm(reqId, compared)
    case HandleEvent.Recovering(reqId, phase) => h.recovering(reqId, phase)
    case HandleEvent.Reject(reqId, errors, isOutdatedPage) =>
      h.refuse(reqId, errors, isOutdatedPage)
    case HandleEvent.Fail(reqId, message) => h.fail(reqId, message = message)
    case HandleEvent.Shown(position) => h.shownAt(position)
    case HandleEvent.Unshown(refusal, fields) => h.unshown(refusal, fields)

  def applyToAction[S, C, A](
      h: ActionHandle[S, C, A],
      e: HandleEvent
  ): ActionHandle[S, C, A] = e match
    case HandleEvent.Confirm(reqId, _) => h.confirm(reqId)
    case HandleEvent.Recovering(reqId, phase) => h.recovering(reqId, phase)
    case HandleEvent.Reject(reqId, errors, isOutdatedPage) =>
      h.refuse(reqId, errors, isOutdatedPage)
    case HandleEvent.Fail(reqId, message) => h.fail(reqId, message)
    case HandleEvent.Shown(_) | HandleEvent.Unshown(_, _) => h

  def applyToQuery[S, C, A, R](
      h: QueryHandle[S, C, A, R],
      e: HandleEvent
  ): QueryHandle[S, C, A, R] = e match
    case HandleEvent.Reject(reqId, errors, _) => h.reject(reqId, errors)
    case HandleEvent.Fail(reqId, message) => h.fail(reqId, message)
    case HandleEvent.Confirm(_, _) | HandleEvent.Recovering(_, _) | HandleEvent.Shown(_) |
        HandleEvent.Unshown(_, _) =>
      h

private[marcel] enum CommandOwnership:
  case Active, Retained

private[marcel] final case class OpenRefusals(
    editConflict: Option[ClientReqId],
    fieldRefusals: List[FieldRefusal]
)

/** Applies lifecycle events to handles in a page model. */
trait HandleScan[T]:
  def transform(t: T, e: HandleEvent): T
  def bindQuery(t: T, reqId: ClientReqId): Option[BoundQuery[T]]
  private[marcel] def commandOwnership(t: T, reqId: ClientReqId): Option[CommandOwnership] = None
  private[marcel] def openRefusals(t: T): List[OpenRefusals] = Nil
  private[marcel] final def openEditConflicts(t: T): List[ClientReqId] =
    openRefusals(t).flatMap(_.editConflict)
  private[marcel] final def fieldRefusals(t: T): List[FieldRefusal] =
    openRefusals(t).flatMap(_.fieldRefusals)

private[marcel] trait BoundQuery[Page]:
  type Result
  def decoder: Decoder[Result]
  def resolve(page: Page, result: Result): Page

object HandleScan:

  /** Refuses, at compile time, a handle that lifecycle events could not reach. */
  inline def derived[Page](using m: Mirror.SumOf[Page]): HandleScan[Page] =
    ${ HandleScanMacro.derivedImpl[Page]('m) }

  private[marcel] def sumScan[Page](m: Mirror.SumOf[Page], caseScans: Array[HandleScan[?]]) =
    new HandleScan[Page]:
      override private[marcel] def commandOwnership(
          page: Page,
          reqId: ClientReqId
      ): Option[CommandOwnership] =
        caseScans(m.ordinal(page)).asInstanceOf[HandleScan[Page]].commandOwnership(page, reqId)

      override private[marcel] def openRefusals(page: Page): List[OpenRefusals] =
        caseScans(m.ordinal(page)).asInstanceOf[HandleScan[Page]].openRefusals(page)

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

  private[marcel] def productScanOf[T](pm: Mirror.ProductOf[T], fieldScans: Array[HandleScan[?]]) =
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

      override private[marcel] def openRefusals(t: T): List[OpenRefusals] =
        val product = t.asInstanceOf[Product]
        fieldScans.indices.iterator
          .flatMap(index =>
            fieldScans(index)
              .asInstanceOf[HandleScan[Any]]
              .openRefusals(product.productElement(index))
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

  private[marcel] object FormScan extends HandleScan[CommandFormHandle[Any, Any, Any]]:
    override private[marcel] def commandOwnership(
        h: CommandFormHandle[Any, Any, Any],
        reqId: ClientReqId
    ): Option[CommandOwnership] =
      Option.when(h.lastReqId.contains(reqId))(CommandOwnership.Active)

    override private[marcel] def openRefusals(
        h: CommandFormHandle[Any, Any, Any]
    ): List[OpenRefusals] = List(OpenRefusals(h.openEditConflict, h.fieldRefusal.toList))

    def transform(
        h: CommandFormHandle[Any, Any, Any],
        e: HandleEvent
    ): CommandFormHandle[Any, Any, Any] =
      HandleEvent.applyToForm(h, e)
    def bindQuery(
        h: CommandFormHandle[Any, Any, Any],
        reqId: ClientReqId
    ): Option[BoundQuery[CommandFormHandle[Any, Any, Any]]] = None

  private[marcel] object ActionScan extends HandleScan[ActionHandle[Any, Any, Any]]:
    override private[marcel] def commandOwnership(
        h: ActionHandle[Any, Any, Any],
        reqId: ClientReqId
    ): Option[CommandOwnership] =
      if h.lastReqId.contains(reqId) then Some(CommandOwnership.Active)
      else Option.when(h.retains(reqId))(CommandOwnership.Retained)

    override private[marcel] def openRefusals(
        h: ActionHandle[Any, Any, Any]
    ): List[OpenRefusals] = List(OpenRefusals(h.editConflict.map(_.reqId), h.fieldRefusals))

    def transform(h: ActionHandle[Any, Any, Any], e: HandleEvent): ActionHandle[Any, Any, Any] =
      HandleEvent.applyToAction(h, e)
    def bindQuery(
        h: ActionHandle[Any, Any, Any],
        reqId: ClientReqId
    ): Option[BoundQuery[ActionHandle[Any, Any, Any]]] = None

  private[marcel] def queryScan[S, C, A, R]: HandleScan[QueryHandle[S, C, A, R]] =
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

  private[marcel] def identityScan[T]: HandleScan[T] = IdentityScan.asInstanceOf[HandleScan[T]]
