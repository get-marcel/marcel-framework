package marcel.server

import marcel.core.RefTo
import marcel.server.StartupCacheApp.*
import marcel.transport.{CommandRequest, QueryRequest, QueryResponse}

import cats.effect.{IO, Resource}
import cats.effect.std.UUIDGen
import cats.syntax.all.*
import io.circe.{Decoder, Encoder}
import io.circe.parser.decode
import io.circe.syntax.*

import java.net.URI
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.time.Duration

/** Sends requests to a served [[StartupCacheApp]]. An answer other than 200 is a failure. */
private[marcel] final class StartupCacheClient private (port: Int, client: HttpClient):

  def schema: IO[Unit] = send("schema", _.GET()).void

  def createOrders(count: Int): IO[List[RefTo[TrainingOrder]]] =
    List
      .range(0, count)
      .traverse_(number => command(CreateTrainingOrderCommand(s"Customer $number"))) *>
      query[ListTrainingOrders, TrainingOrders](ListTrainingOrders()).map(_.orders.map(_.id))

  /** Changes an order, reads it alone and among all, and asks for a quote. */
  def useOrder(order: RefTo[TrainingOrder]): IO[TrainingQuote] =
    for
      _ <- command(SetTrainingQuantityCommand(order, quantity = 3))
      _ <- query[FindTrainingOrder, FoundTrainingOrder](FindTrainingOrder(order))
      _ <- query[ListTrainingOrders, TrainingOrders](ListTrainingOrders())
      items = List.range(1, 11).map(number => QuoteItem(s"Product $number", number, 250))
      quote <- query[QuoteTrainingOrder, TrainingQuote](QuoteTrainingOrder(items))
    yield quote

  private def command[A: Encoder](args: A): IO[Unit] =
    UUIDGen
      .randomString[IO]
      .flatMap(id => post("commands", args, CommandRequest(args.asJson, clientReqId = id)))
      .void

  private def query[A: Encoder, R: Decoder](args: A): IO[R] =
    post("queries", args, QueryRequest(args.asJson))
      .flatMap(body => IO.fromEither(decode[QueryResponse[R]](body)))
      .map(_.result)

  private def post[A, B: Encoder](kind: String, args: A, body: B): IO[String] =
    send(
      s"$kind/${args.getClass.getSimpleName}",
      _.header("Content-Type", "application/json")
        .POST(HttpRequest.BodyPublishers.ofString(body.asJson.noSpaces))
    )

  private def send(
      path: String,
      describe: HttpRequest.Builder => HttpRequest.Builder
  ): IO[String] =
    val request = HttpRequest
      .newBuilder(URI.create(s"http://127.0.0.1:$port/__marcel/$path"))
      .timeout(Duration.ofSeconds(10))
    IO.interruptible(client.send(describe(request).build(), HttpResponse.BodyHandlers.ofString()))
      .flatMap(response =>
        IO.raiseUnless(response.statusCode == 200)(
          IllegalStateException(s"$path answered ${response.statusCode}: ${response.body}")
        ).as(response.body)
      )

private[marcel] object StartupCacheClient:
  /** Close it before the server, which waits for open connections to end. */
  def open(port: Int): Resource[IO, StartupCacheClient] =
    Resource
      .fromAutoCloseable(
        IO(HttpClient.newBuilder.version(HttpClient.Version.HTTP_1_1).build())
      )
      .map(StartupCacheClient(port, _))
