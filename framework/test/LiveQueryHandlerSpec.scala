package marcel.test

import java.nio.file.Files as JFiles
import java.time.Instant

import cats.effect.IO
import io.circe.{Decoder, Encoder, Json}
import marcel.boot.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.forms.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.server.*
import marcel.values.*
import marcel.effects.CommandPortRegistry
import munit.CatsEffectSuite

object LiveQueryHandlerFixture:
  final case class StockArgs(shelf: String) derives MarcelCodec

  val stockEntity: EntityName = EntityName("stock")
  val failure = new IllegalStateException("no stock for this shelf")

  def stockOf(shelf: String)(using db: TypedDb[Any]): Int =
    db.rawDb
      .getOrElse(stockEntity, Map.empty)
      .get(Ref(shelf))
      .flatMap(_.get("units"))
      .flatMap(_.asNumber)
      .flatMap(_.toInt)
      .getOrElse(throw failure)

  object ShelfStock extends LiveQuerySpec[Any, Any, StockArgs, User, Int]:
    val access = AccessRule.authenticated[Any, StockArgs]

  object ShelfStockHandler extends LiveQueryHandler(ShelfStock):
    def run(args: StockArgs, actor: User)(using db: TypedDb[Any]): Int = stockOf(args.shelf)

  object PublicStock extends LiveQuerySpec[Any, Any, StockArgs, Unit, Int]:
    val access = AccessRule.public[Any, StockArgs]

  object PublicStockHandler extends PublicLiveQueryHandler(PublicStock):
    def run(args: StockArgs)(using db: TypedDb[Any]): Int = stockOf(args.shelf)

  object BrokenRule extends LiveQuerySpec[Any, Any, StockArgs, Unit, Int]:
    val access = AccessRule.proving[Any, Any, StockArgs, Unit]((_, _) => throw failure)

  object BrokenRuleHandler extends PublicLiveQueryHandler(BrokenRule):
    def run(args: StockArgs)(using db: TypedDb[Any]): Int = 0

  final case class RecursiveArgs(depth: String)
  object RecursiveArgs:
    given Encoder[RecursiveArgs] = Encoder.encodeString.contramap(_.depth)
    given Decoder[RecursiveArgs] =
      Decoder.decodeString.map(_ => RecursiveArgs(EndlessRecursion.depth(0).toString))

  object RecursiveArguments extends LiveQuerySpec[Any, Any, RecursiveArgs, Unit, Int]:
    val access = AccessRule.public[Any, RecursiveArgs]

  object RecursiveArgumentsHandler extends PublicLiveQueryHandler(RecursiveArguments):
    def run(args: RecursiveArgs)(using db: TypedDb[Any]): Int = 0

  object SharedName extends QuerySpec[Any, Any, StockArgs, Unit, Int]:
    override val name: QueryName = QueryName("PublicStock")
    def access: AccessRule[Any, Any, StockArgs, Unit] = AccessRule.public[Any, StockArgs]

  object SharedNameQuery
      extends ServerQueryHandler[Any, Any, Any, StockArgs, Unit, Int](SharedName):
    def run(args: StockArgs, proof: Unit, ports: Any)(using db: TypedDb[Any]) = Right(0)

class LiveQueryHandlerSpec extends CatsEffectSuite:
  import LiveQueryHandlerFixture.*

  private val user = User(
    RefTo[User]("user-1"),
    Instant.EPOCH,
    Instant.EPOCH,
    Email.unsafe("ada@example.com"),
    true,
    PermissionScopes.empty
  )
  private val db: TypedDb[Any] =
    TypedDb.detached[Any](Map(stockEntity -> Map(Ref("a") -> Map("units" -> Json.fromInt(3)))))
  private val shelfA = StockArgs("a")

  private def answer(
      handler: LiveQueryHandler[Any, Any, ?, ?, ?],
      key: LiveQueryKey,
      actor: Option[User]
  ): Either[LiveQueryFault, Json] =
    handler.admit(key, actor, (), db).flatMap(_.resultFrom(db))

  private def options(
      liveQueries: List[LiveQueryHandler[?, Unit, ?, ?, ?]],
      queries: List[ServerQueryHandler[?, Unit, Unit, ?, ?, ?]] = Nil
  ): RuntimeOptions[Unit, Unit, Unit] =
    RuntimeOptions[Unit, Unit, Unit](
      appPublicUrl = AppPublicUrl.forScenarios,
      commandPorts = CommandPortRegistry(()),
      readPolicy = ReadPolicy.denyAll,
      authContextEncoder = Encoder.encodeUnit,
      dbPath = JFiles.createTempFile("live-query-handler-", ".db"),
      entities = Nil,
      ports = (),
      queries = queries,
      liveQueries = liveQueries
    )

  private def bootMessage(options: RuntimeOptions[Unit, Unit, Unit]): IO[String] =
    Runtime.create(options).use(_ => IO.unit).attempt.map {
      case Left(error) => error.getMessage
      case Right(_) => fail("boot should have refused the live query catalog")
    }

  test("a handler runs with the proof its access rule returned"):
    assertEquals(
      answer(ShelfStockHandler, ShelfStock.key(shelfA), Some(user)),
      Right(Json.fromInt(3))
    )
    assertEquals(ShelfStockHandler.run(shelfA, user)(using db), 3)

  test("a public handler runs without an actor"):
    assertEquals(
      answer(PublicStockHandler, PublicStock.key(shelfA), None),
      Right(Json.fromInt(3))
    )
    assertEquals(PublicStockHandler.run(shelfA)(using db), 3)
    assertEquals(PublicStockHandler.run(shelfA, ())(using db), 3)

  test("a refused access rule is a denial and the handler does not run"):
    assertEquals(
      answer(ShelfStockHandler, ShelfStock.key(StockArgs("missing")), None),
      Left(LiveQueryFault.AccessDenied)
    )

  test("arguments the spec cannot decode are a fault of their own"):
    val key = LiveQueryKey.of(ShelfStock.name, Json.obj("shelf" -> Json.fromInt(3)))
    assertEquals(
      answer(ShelfStockHandler, key, Some(user)),
      Left(LiveQueryFault.UndecodableArguments)
    )

  test("a throw in the handler or in the access rule is returned with its error"):
    assertEquals(
      answer(ShelfStockHandler, ShelfStock.key(StockArgs("missing")), Some(user)),
      Left(LiveQueryFault.HandlerError(failure))
    )
    assertEquals(
      answer(BrokenRuleHandler, BrokenRule.key(shelfA), None),
      Left(LiveQueryFault.HandlerError(failure))
    )

  test("a run's outcome keeps the result and tells a denial from a failure"):
    assertEquals(
      LiveQueryFault.outcomeOf(Right(Json.fromInt(3))),
      LiveQueryOutcome.Ready(Json.fromInt(3))
    )
    assertEquals(
      LiveQueryFault.outcomeOf(Left(LiveQueryFault.AccessDenied)),
      LiveQueryOutcome.Failure(LiveQueryFailure.Denied)
    )
    List(
      LiveQueryFault.UnknownQuery,
      LiveQueryFault.UndecodableArguments,
      LiveQueryFault.HandlerError(failure)
    ).foreach(fault =>
      assertEquals(
        LiveQueryFault.outcomeOf(Left(fault)),
        LiveQueryOutcome.Failure(LiveQueryFailure.Failed)
      )
    )

  test("an app without live queries rejects every key"):
    Runtime.create(options(Nil)).use { runtime =>
      IO(
        assertEquals(
          runtime.runLiveQuery(ShelfStock.key(shelfA), Some(user.id), db),
          Left(LiveQueryFault.UnknownQuery)
        )
      )
    }

  test("the runtime runs a registered live query and reports an unknown name"):
    Runtime.create(options(List(ShelfStockHandler, PublicStockHandler))).use { runtime =>
      IO {
        assertEquals(
          runtime.runLiveQuery(PublicStock.key(shelfA), None, db),
          Right(Json.fromInt(3))
        )
        assertEquals(
          runtime.runLiveQuery(PublicStock.key(StockArgs("missing")), None, db),
          Left(LiveQueryFault.HandlerError(failure))
        )
        assertEquals(
          runtime.runLiveQuery(ShelfStock.key(shelfA), None, db),
          Left(LiveQueryFault.AccessDenied)
        )
        assertEquals(
          runtime.runLiveQuery(LiveQueryKey.of(QueryName("Unknown"), Json.obj()), None, db),
          Left(LiveQueryFault.UnknownQuery)
        )
      }
    }

  test("endless recursion in an arguments decoder fails that query"):
    Runtime.create(options(List(RecursiveArgumentsHandler))).use { runtime =>
      IO(
        runtime.runLiveQuery(RecursiveArguments.key(RecursiveArgs("a")), None, db) match
          case Left(LiveQueryFault.HandlerError(_: AppCodeFailure)) => ()
          case other => fail(s"expected a handler error, got $other")
      )
    }

  test("a recorded query throw becomes a query incident with its stack"):
    Runtime.create(options(Nil)).use { runtime =>
      runtime.recordQueryThrow(PublicStock.name, failure) *> IO {
        val (_, incidents) = runtime.incidents.since(0)
        assertEquals(
          incidents.map(incident => (incident.kind, incident.name, incident.message)),
          List(("query", "PublicStock", "IllegalStateException: no stock for this shelf"))
        )
        assert(incidents.head.detail.exists(_.contains("LiveQueryHandlerFixture")))
      }
    }

  test("boot refuses a live query name registered more than once"):
    bootMessage(options(List(ShelfStockHandler, PublicStockHandler, ShelfStockHandler))).map(
      assertEquals(
        _,
        "boot: live query name check failed: registered more than once: ShelfStock"
      )
    )

  test("boot refuses a live query name shared with a query"):
    bootMessage(options(List(PublicStockHandler), queries = List(SharedNameQuery))).map(
      assertEquals(
        _,
        "boot: live query name check failed: also registered as a query: PublicStock"
      )
    )

  test("boot reports a duplicate and a shared name together"):
    bootMessage(
      options(
        List(PublicStockHandler, ShelfStockHandler, ShelfStockHandler),
        queries = List(SharedNameQuery)
      )
    ).map(
      assertEquals(
        _,
        "boot: live query name check failed: registered more than once: ShelfStock; " +
          "also registered as a query: PublicStock"
      )
    )
