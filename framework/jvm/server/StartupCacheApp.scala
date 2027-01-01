package marcel.server

import marcel.appaccess.DeclaredAccess
import marcel.boot.MarcelApp
import marcel.codec.*
import marcel.core.*
import marcel.effects.Clock
import marcel.entity.*
import marcel.forms.MarcelValidator
import marcel.handlers.{PureHandler, ServerQueryHandler}
import marcel.policy.*
import marcel.read.{QuerySpec, TypedDb}
import marcel.rules.{Invariant, InvariantSet, Invariants}

import java.nio.file.Path
import java.time.Instant

/** The app that [[StartupCacheTrainer]] serves. Its requests take the paths that every app's
  * requests take: a saved row, a computed answer, a lookup by id and a list.
  */
private[marcel] object StartupCacheApp:

  final case class TrainingOrder(
      id: RefTo[TrainingOrder],
      createdAt: Instant,
      updatedAt: Instant,
      customer: String,
      quantity: Int
  ) extends Entity[TrainingOrder] derives MarcelCodec, MarcelEntity
  object TrainingOrder extends MarcelEntityCompanion[TrainingOrder]
  final case class NewTrainingOrder(customer: String, quantity: Int) derives MarcelCodec

  final case class Schema(trainingOrders: TrainingOrder)
  final case class AuthContext() derives MarcelCodec
  type Db = TypedDb[Schema]

  final case class CreateTrainingOrderCommand(customer: String) derives MarcelCodec
  object CreateTrainingOrderCommand
      extends CommandSpec[Schema, AuthContext, CreateTrainingOrderCommand, Unit]:
    def access = AccessRule.public
    def validate(args: CreateTrainingOrderCommand, db: Db, clock: Clock) = Nil
    def optimisticHint(args: CreateTrainingOrderCommand, db: Db) =
      List(TrainingOrder.create(NewTrainingOrder(args.customer, 1)).draft)

  final case class SetTrainingQuantityCommand(id: RefTo[TrainingOrder], quantity: Int)
      derives MarcelCodec
  object SetTrainingQuantityCommand
      extends CommandSpec[Schema, AuthContext, SetTrainingQuantityCommand, Unit]:
    def access = AccessRule.public
    def validate(args: SetTrainingQuantityCommand, db: Db, clock: Clock) = Nil
    def optimisticHint(args: SetTrainingQuantityCommand, db: Db) =
      db.trainingOrders.find(args.id).map(_.update(_.copy(quantity = args.quantity)).draft).toList

  final case class ListTrainingOrders() derives MarcelCodec
  final case class TrainingOrders(orders: List[TrainingOrder]) derives MarcelCodec
  object ListTrainingOrders
      extends QuerySpec[Schema, AuthContext, ListTrainingOrders, Unit, TrainingOrders]:
    def access = AccessRule.public

  final case class FindTrainingOrder(id: RefTo[TrainingOrder]) derives MarcelCodec
  final case class FoundTrainingOrder(order: Option[TrainingOrder]) derives MarcelCodec
  object FindTrainingOrder
      extends QuerySpec[Schema, AuthContext, FindTrainingOrder, Unit, FoundTrainingOrder]:
    def access = AccessRule.public

  final case class QuoteItem(product: String, quantity: Int, unitCents: Long) derives MarcelCodec
  final case class QuoteTrainingOrder(items: List[QuoteItem]) derives MarcelCodec
  final case class TrainingQuote(lineCents: List[Long], totalCents: Long) derives MarcelCodec
  object QuoteTrainingOrder
      extends QuerySpec[Schema, AuthContext, QuoteTrainingOrder, Unit, TrainingQuote]:
    def access = AccessRule.public

  object CreateTrainingOrderHandler
      extends PureHandler[Schema, AuthContext, CreateTrainingOrderCommand](
        CreateTrainingOrderCommand
      )
  object SetTrainingQuantityHandler
      extends PureHandler[Schema, AuthContext, SetTrainingQuantityCommand](
        SetTrainingQuantityCommand
      )

  private abstract class QueryHandler[A, R](query: QuerySpec[Schema, AuthContext, A, Unit, R])(using
      MarcelValidator[A]
  ) extends ServerQueryHandler[Schema, AuthContext, Ports, A, Unit, R](query)

  private object ListHandler extends QueryHandler(ListTrainingOrders):
    def run(args: ListTrainingOrders, proof: Unit, ports: Ports)(using db: Db) =
      Right(TrainingOrders(db.trainingOrders.all.toList))
  private object FindHandler extends QueryHandler(FindTrainingOrder):
    def run(args: FindTrainingOrder, proof: Unit, ports: Ports)(using db: Db) =
      Right(FoundTrainingOrder(db.trainingOrders.find(args.id)))
  private object QuoteHandler extends QueryHandler(QuoteTrainingOrder):
    def run(args: QuoteTrainingOrder, proof: Unit, ports: Ports)(using db: Db) =
      val lineCents = args.items.map(item => item.quantity * item.unitCents)
      Right(TrainingQuote(lineCents, lineCents.sum))

  final case class Ports()
  private given DeclaredAccess = DeclaredAccess.inviteOnly

  object App
      extends MarcelApp[
        Schema,
        AuthContext,
        Ports,
        Ports,
        (CreateTrainingOrderHandler.type, SetTrainingQuantityHandler.type)
      ]:
    val name = "startup-cache"
    val dbPath = Path.of("startup-cache.db")
    val commandPorts = Ports()
    val ports = Ports()
    val handlers = (CreateTrainingOrderHandler, SetTrainingQuantityHandler)
    override val queries = List(ListHandler, FindHandler, QuoteHandler)
    val readPolicy = OrderReadPolicy
    override val writePolicy =
      WriteRules.exhaustive[Schema, AuthContext](WriteRule.public[TrainingOrder])
    override val invariants: InvariantSet =
      Invariants.exhaustive[Schema](Invariant.none[TrainingOrder])

  object OrderReadPolicy extends ReadPolicy[Schema]:
    type AuthContext = StartupCacheApp.AuthContext
    def buildAuthContext(actor: Option[User])(using db: Db) = StartupCacheApp.AuthContext()
    def rules = ReadRules.exhaustive[Schema, AuthContext](
      ReadRuleEntry.of[Schema, AuthContext, TrainingOrder](ReadRule.public)
    )
