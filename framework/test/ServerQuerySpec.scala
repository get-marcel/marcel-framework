package marcel.test

import java.time.Instant

import cats.effect.IO
import io.circe.Json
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

import java.nio.file.Files as JFiles
import scala.concurrent.duration.*
import marcel.i18n.TestMessages

/** Covers the read-only query primitive: `ServerQueryHandler` authorization/validation/run via the
  * direct `runOnErrors` path, and `Runtime.invokeQueryByName` end-to-end (including the
  * never-persists guarantee and QUERY_THREW capture).
  */
class ServerQuerySpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 10.seconds

  final case class EchoArgs(msg: String) derives MarcelCodec
  final case class EchoResult(echoed: String) derives MarcelCodec

  private object EchoQuerySpec extends QuerySpec[Any, Unit, EchoArgs, Unit, EchoResult]:
    override val name: QueryName = QueryName("echo")
    def access: AccessRule[Any, Unit, EchoArgs, Unit] = AccessRule.public[Any, EchoArgs]

  private object EchoQuery
      extends ServerQueryHandler[Any, Unit, Any, EchoArgs, Unit, EchoResult](EchoQuerySpec):
    def run(args: EchoArgs, proof: Unit, ports: Any)(using db: TypedDb[Any]) =
      Right(EchoResult(args.msg))

  final case class WhoAmIArgs() derives MarcelCodec
  final case class WhoAmIResult(userId: String) derives MarcelCodec

  private object WhoAmIQuerySpec extends QuerySpec[Any, Unit, WhoAmIArgs, User, WhoAmIResult]:
    override val name: QueryName = QueryName("whoami")
    def access: AccessRule[Any, Unit, WhoAmIArgs, User] = AccessRule.authenticated[Any, WhoAmIArgs]

  private object WhoAmIQuery
      extends ServerQueryHandler[Any, Unit, Any, WhoAmIArgs, User, WhoAmIResult](WhoAmIQuerySpec):
    def run(args: WhoAmIArgs, proof: User, ports: Any)(using db: TypedDb[Any]) =
      Right(WhoAmIResult(proof.id.value))

  final case class VArgs(name: String) derives MarcelCodec
  object VArgs:
    given MarcelValidator[VArgs] =
      MarcelValidator[VArgs] { value =>
        Option
          .when(value.name.trim.isEmpty)(
            ValidationError.Field("name", ValidationCode.MustBeNonEmpty)
          )
          .toList
      }

  private object ValidatedQuerySpec extends QuerySpec[Any, Unit, VArgs, Unit, EchoResult]:
    override val name: QueryName = QueryName("validated_query")
    def access: AccessRule[Any, Unit, VArgs, Unit] = AccessRule.public[Any, VArgs]

  private object ValidatedQuery
      extends ServerQueryHandler[Any, Unit, Any, VArgs, Unit, EchoResult](ValidatedQuerySpec):
    def run(args: VArgs, proof: Unit, ports: Any)(using db: TypedDb[Any]) =
      Right(EchoResult("should not be reached"))

  private object DenyQuerySpec extends QuerySpec[Any, Unit, EchoArgs, Nothing, EchoResult]:
    override val name: QueryName = QueryName("deny_query")
    def access: AccessRule[Any, Unit, EchoArgs, Nothing] =
      AccessRule.deny[Any, EchoArgs]("FORBIDDEN", TestMessages.text("nope"))

  private object DenyQuery
      extends ServerQueryHandler[Any, Unit, Any, EchoArgs, Nothing, EchoResult](DenyQuerySpec):
    def run(args: EchoArgs, proof: Nothing, ports: Any)(using db: TypedDb[Any]) =
      Right(EchoResult("unreachable"))

  // External-effect (driver 1): a query that reaches a fake port through `ports`.
  trait Catalog:
    def search_!(term: String): List[String]
  private object FakeCatalog extends Catalog:
    def search_!(term: String): List[String] = List(s"$term-a", s"$term-b")

  final case class SearchArgs(term: String) derives MarcelCodec
  final case class SearchResult(hits: List[String]) derives MarcelCodec

  private object SearchQuerySpec extends QuerySpec[Any, Unit, SearchArgs, Unit, SearchResult]:
    override val name: QueryName = QueryName("search")
    def access: AccessRule[Any, Unit, SearchArgs, Unit] = AccessRule.public[Any, SearchArgs]

  private object SearchQuery
      extends ServerQueryHandler[Any, Unit, Catalog, SearchArgs, Unit, SearchResult](
        SearchQuerySpec
      ):
    def run(args: SearchArgs, proof: Unit, ports: Catalog)(using db: TypedDb[Any]) =
      Right(SearchResult(ports.search_!(args.term)))

  private object ThrowQuerySpec extends QuerySpec[Any, Unit, EchoArgs, Unit, EchoResult]:
    override val name: QueryName = QueryName("throw_query")
    def access: AccessRule[Any, Unit, EchoArgs, Unit] = AccessRule.public[Any, EchoArgs]

  private object ThrowQuery
      extends ServerQueryHandler[Any, Unit, Any, EchoArgs, Unit, EchoResult](ThrowQuerySpec):
    def run(args: EchoArgs, proof: Unit, ports: Any)(using db: TypedDb[Any]) =
      throw new RuntimeException("boom")

  private object RecurseQuerySpec extends QuerySpec[Any, Unit, EchoArgs, Unit, EchoResult]:
    override val name: QueryName = QueryName("recurse_query")
    def access: AccessRule[Any, Unit, EchoArgs, Unit] = AccessRule.public[Any, EchoArgs]

  private object RecurseQuery
      extends ServerQueryHandler[Any, Unit, Any, EchoArgs, Unit, EchoResult](RecurseQuerySpec):
    def run(args: EchoArgs, proof: Unit, ports: Any)(using db: TypedDb[Any]) =
      Right(EchoResult(EndlessRecursion.depth(0).toString))

  private def testUser(id: RefTo[User]): User =
    User(
      id = id,
      createdAt = Instant.EPOCH,
      updatedAt = Instant.EPOCH,
      email = Email.unsafe(s"${id.value.take(8)}@example.com"),
      isActive = true,
      scopes = PermissionScopes.empty
    )

  test("public query returns its result without an actor"):
    EchoQuery.runOnErrors(TypedDb.detached(Map.empty), EchoArgs("hi"), None, (), ()) match
      case Right(json) => assertEquals(json.hcursor.get[String]("echoed"), Right("hi"))
      case Left(errs) => fail(s"expected result, got $errs")

  test("authenticated query rejects an anonymous caller with REQUIRES_LOGIN"):
    WhoAmIQuery.runOnErrors(TypedDb.detached(Map.empty), WhoAmIArgs(), None, (), ()) match
      case Left(errs) => assertEquals(errs.map(_.code), List("REQUIRES_LOGIN"))
      case Right(json) => fail(s"expected rejection, got $json")

  test("authenticated query returns the proven User to the body"):
    val id = RefTo[User]("019e2188-aaaa-7000-8000-00000000a11c")
    WhoAmIQuery.runOnErrors(
      TypedDb.detached(Map.empty),
      WhoAmIArgs(),
      Some(testUser(id)),
      (),
      ()
    ) match
      case Right(json) => assertEquals(json.hcursor.get[String]("userId"), Right(id.value))
      case Left(errs) => fail(s"expected result, got $errs")

  test("args validation rejects before run"):
    ValidatedQuery.runOnErrors(TypedDb.detached(Map.empty), VArgs("  "), None, (), ()) match
      case Left(errs) => assertEquals(errs.map(_.code), List("MUST_BE_NON_EMPTY"))
      case Right(json) => fail(s"expected validation rejection, got $json")

  test("deny access rule rejects with FORBIDDEN"):
    DenyQuery.runOnErrors(TypedDb.detached(Map.empty), EchoArgs("x"), None, (), ()) match
      case Left(errs) => assertEquals(errs.map(_.code), List("FORBIDDEN"))
      case Right(json) => fail(s"expected forbidden, got $json")

  test("query reaches an external port through ports"):
    SearchQuery.runOnErrors(
      TypedDb.detached(Map.empty),
      SearchArgs("q"),
      None,
      FakeCatalog,
      ()
    ) match
      case Right(json) =>
        assertEquals(json.hcursor.get[List[String]]("hits"), Right(List("q-a", "q-b")))
      case Left(errs) => fail(s"expected result, got $errs")

  private val thingDef = EntityDef[Json](
    name = EntityName("thing"),
    fields = Map("name" -> FieldDef.Str(required = true))
  )

  private def freshOpts: IO[RuntimeOptions[Unit, Unit, Unit]] =
    IO(JFiles.createTempFile("server-query-spec-", ".db")).map { p =>
      RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        dbPath = p,
        entities = List(thingDef),
        ports = (),
        handlers = Nil,
        queries = List(EchoQuery, ThrowQuery, RecurseQuery)
      )
    }

  test("invokeQueryByName returns the encoded result and appends no events"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        for
          result <- runtime.invokeQueryByName(
            QueryName("echo"),
            Json.obj("msg" -> Json.fromString("yo"))
          )
          db <- runtime.state
        yield
          result match
            case Right(json) => assertEquals(json.hcursor.get[String]("echoed"), Right("yo"))
            case Left(errs) => fail(s"expected result, got $errs")
          // The never-persists guarantee: a query touches no rows.
          assertEquals(db(EntityName("thing")).size, 0)
      }
    yield ()

  test("invokeQueryByName raises UnknownQueryError for an unregistered query"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        runtime
          .invokeQueryByName(QueryName("nope"), Json.obj())
          .attempt
          .map {
            case Left(_: UnknownQueryError) => ()
            case other => fail(s"expected UnknownQueryError, got $other")
          }
      }
    yield ()

  test("a query refused with a defect lands on the incident ring"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        for result <- runtime.invokeQueryByName(QueryName("echo"), Json.arr())
        yield
          assertEquals(result.left.map(_.map(_.code)), Left(List("INVALID_ARGS")))
          assertEquals(
            runtime.incidents.since(0L)._2.map(incident => (incident.kind, incident.name)),
            List(("defect", "echo"))
          )
      }
    yield ()

  test("endless recursion in a query becomes a QUERY_THREW rejection"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        runtime
          .invokeQueryByName(QueryName("recurse_query"), Json.obj("msg" -> Json.fromString("x")))
          .map(result => assertEquals(result.left.map(_.map(_.code)), Left(List("QUERY_THREW"))))
      }
    yield ()

  test("a throwing query body becomes a QUERY_THREW rejection, not a crash"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        runtime
          .invokeQueryByName(QueryName("throw_query"), Json.obj("msg" -> Json.fromString("x")))
          .map {
            case Left(errs) => assertEquals(errs.map(_.code), List("QUERY_THREW"))
            case Right(json) => fail(s"expected QUERY_THREW, got $json")
          }
      }
    yield ()
