package marcel.server

import marcel.boot.RuntimeOptions
import marcel.codec.*
import marcel.core.*
import marcel.effects.{Clock, CommandPortRegistry}
import marcel.entity.*
import marcel.forms.MarcelValidator
import marcel.handlers.{PureHandler, ServerQueryHandler}
import marcel.policy.*
import marcel.read.{QuerySpec, TypedDb}
import marcel.values.MoneyCents

import io.circe.Encoder

import java.nio.file.Path
import java.time.Instant

private[marcel] object StartupCacheApp:
  // A clean build cannot expand `MarcelApp` or `db.trainingOrders` in here.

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
  type Db = TypedDb[Schema]

  final case class CreateTrainingOrderCommand(customer: String) derives MarcelCodec
  object CreateTrainingOrderCommand
      extends CommandSpec[Schema, Unit, CreateTrainingOrderCommand, Unit]:
    def access = AccessRule.public
    def validate(args: CreateTrainingOrderCommand, db: Db, clock: Clock) = Nil
    def optimisticHint(args: CreateTrainingOrderCommand, db: Db) =
      List(TrainingOrder.create(NewTrainingOrder(args.customer, 1)).draft)

  final case class SetTrainingQuantityCommand(id: RefTo[TrainingOrder], quantity: Int)
      derives MarcelCodec
  object SetTrainingQuantityCommand
      extends CommandSpec[Schema, Unit, SetTrainingQuantityCommand, Unit]:
    def access = AccessRule.public
    def validate(args: SetTrainingQuantityCommand, db: Db, clock: Clock) = Nil
    def optimisticHint(args: SetTrainingQuantityCommand, db: Db) =
      db.view[TrainingOrder]
        .find(args.id)
        .map(_.update(_.copy(quantity = args.quantity)).draft)
        .toList

  final case class ListTrainingOrders() derives MarcelCodec
  final case class TrainingOrders(orders: List[TrainingOrder]) derives MarcelCodec
  object ListTrainingOrders
      extends QuerySpec[Schema, Unit, ListTrainingOrders, Unit, TrainingOrders]:
    def access = AccessRule.public

  final case class FindTrainingOrder(id: RefTo[TrainingOrder]) derives MarcelCodec
  final case class FoundTrainingOrder(order: Option[TrainingOrder]) derives MarcelCodec
  object FindTrainingOrder
      extends QuerySpec[Schema, Unit, FindTrainingOrder, Unit, FoundTrainingOrder]:
    def access = AccessRule.public

  final case class QuoteItem(product: String, quantity: Int, unitPrice: MoneyCents["USD"])
      derives MarcelCodec
  final case class QuoteTrainingOrder(items: List[QuoteItem]) derives MarcelCodec
  final case class TrainingQuote(lines: List[MoneyCents["USD"]], total: MoneyCents["USD"])
      derives MarcelCodec
  object QuoteTrainingOrder
      extends QuerySpec[Schema, Unit, QuoteTrainingOrder, Unit, TrainingQuote]:
    def access = AccessRule.public

  private object CreateHandler
      extends PureHandler[Schema, Unit, CreateTrainingOrderCommand](CreateTrainingOrderCommand)
  private object SetQuantityHandler
      extends PureHandler[Schema, Unit, SetTrainingQuantityCommand](SetTrainingQuantityCommand)

  private abstract class QueryHandler[A, R](query: QuerySpec[Schema, Unit, A, Unit, R])(using
      MarcelValidator[A]
  ) extends ServerQueryHandler[Schema, Unit, Unit, A, Unit, R](query)

  private object ListHandler extends QueryHandler(ListTrainingOrders):
    def run(args: ListTrainingOrders, proof: Unit, ports: Unit)(using db: Db) =
      Right(TrainingOrders(db.view[TrainingOrder].all))
  private object FindHandler extends QueryHandler(FindTrainingOrder):
    def run(args: FindTrainingOrder, proof: Unit, ports: Unit)(using db: Db) =
      Right(FoundTrainingOrder(db.view[TrainingOrder].find(args.id)))
  private object QuoteHandler extends QueryHandler(QuoteTrainingOrder):
    def run(args: QuoteTrainingOrder, proof: Unit, ports: Unit)(using db: Db) =
      val lines =
        args.items.map(item => MoneyCents.unsafe["USD"](item.quantity * item.unitPrice.value))
      Right(TrainingQuote(lines, MoneyCents.unsafe(lines.map(_.value).sum)))

  private object OrderReadPolicy extends ReadPolicy[Schema]:
    type AuthContext = Unit
    def buildAuthContext(actor: Option[User])(using db: Db) = ()
    def rules = ReadRules.exhaustive[Schema, Unit](
      ReadRuleEntry.of[Schema, Unit, TrainingOrder](ReadRule.public)
    )

  def options(dbPath: Path): RuntimeOptions[Unit, Unit, Unit] =
    RuntimeOptions(
      dbPath = dbPath,
      entities = SchemaEntities.derived[Schema].list,
      commandPorts = CommandPortRegistry.withoutPorts,
      ports = (),
      handlers = List(CreateHandler, SetQuantityHandler),
      queries = List(ListHandler, FindHandler, QuoteHandler),
      appPublicUrl = AppPublicUrl.forScenarios,
      readPolicy = OrderReadPolicy,
      authContextEncoder = Encoder.encodeUnit,
      writePolicy = WriteRules.exhaustive[Schema, Unit](WriteRule.public[TrainingOrder])
    )
