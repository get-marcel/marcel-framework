package marcel.server

import marcel.core.{CommandSpec, RefTo}
import marcel.read.QuerySpec
import marcel.server.StartupCacheApp.*
import marcel.sync.{AuthorizedUpdate, SyncCommandRequest, SyncCommandResponse, SyncCoverRequest}
import marcel.transport.{CommandRequest, QueryRequest, QueryResponse}
import marcel.values.MoneyCents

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

  def createOrders(count: Int): IO[Unit] =
    List
      .range(0, count)
      .traverse_(number =>
        command(CreateTrainingOrderCommand, CreateTrainingOrderCommand(s"Customer $number"))
      )

  def listOrders: IO[List[TrainingOrder]] =
    query(ListTrainingOrders, ListTrainingOrders()).map(_.orders)

  def useOrder(order: RefTo[TrainingOrder], quantity: Int): IO[StartupCacheClient.OrderAnswers] =
    val items =
      List.range(1, 11).map(number => QuoteItem(s"Product $number", number, MoneyCents.unsafe(250)))
    for
      change <- command(SetTrainingQuantityCommand, SetTrainingQuantityCommand(order, quantity))
      found <- query(FindTrainingOrder, FindTrainingOrder(order))
      listed <- listOrders
      quote <- query(QuoteTrainingOrder, QuoteTrainingOrder(items))
    yield StartupCacheClient.OrderAnswers(change, found.order, listed, quote)

  private def command[A](
      spec: CommandSpec[Schema, Unit, A, Unit],
      args: A
  ): IO[AuthorizedUpdate[Unit]] =
    for
      id <- UUIDGen.randomString[IO]
      request = SyncCommandRequest(
        CommandRequest(
          spec.argsEncoder(args),
          clientReqId = id,
          signature = Some(spec.sensitiveArgFields.signature)
        ),
        SyncCoverRequest(covers = Set.empty)
      )
      response <- post[SyncCommandRequest, SyncCommandResponse[Unit]](
        s"commands/${spec.name.value}?sync=2",
        request
      )
    yield response.update

  private def query[A, R](spec: QuerySpec[Schema, Unit, A, Unit, R], args: A): IO[R] =
    given Decoder[R] = spec.resultDecoder
    post[QueryRequest, QueryResponse[R]](
      s"queries/${spec.name.value}",
      QueryRequest(spec.argsEncoder(args))
    ).map(_.result)

  private def post[Body: Encoder, Answer: Decoder](path: String, body: Body): IO[Answer] =
    send(
      path,
      _.header("Content-Type", "application/json")
        .POST(HttpRequest.BodyPublishers.ofString(body.asJson.noSpaces))
    ).flatMap(answer => IO.fromEither(decode[Answer](answer)))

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
  final case class OrderAnswers(
      change: AuthorizedUpdate[Unit],
      found: Option[TrainingOrder],
      listed: List[TrainingOrder],
      quote: TrainingQuote
  )

  /** Close it before the server, which waits for open connections to end. */
  def open(port: Int): Resource[IO, StartupCacheClient] =
    Resource
      .fromAutoCloseable(
        IO(HttpClient.newBuilder.version(HttpClient.Version.HTTP_1_1).build())
      )
      .map(StartupCacheClient(port, _))
