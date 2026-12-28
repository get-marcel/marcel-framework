package marcel.cli.cloud

import cats.data.NonEmptyList
import munit.FunSuite

import java.nio.file.Path

class CloudArgumentsSpec extends FunSuite:

  private def parse(args: String*) = CloudArguments.parse(args.toList)

  private val reachNeeded =
    "marcel token create takes --app NAME or --account, and only one of them."

  test("each command without options is read, and an option is refused") {
    List(
      List("login") -> CloudCommand.Login,
      List("logout") -> CloudCommand.Logout,
      List("whoami") -> CloudCommand.WhoAmI,
      List("token", "list") -> CloudCommand.TokenList,
      List("token", "revoke", "t1") -> CloudCommand.TokenRevoke(CloudTokenId("t1"))
    ).foreach { (args, command) =>
      assertEquals(CloudArguments.parse(args), Some(Right(command)))
      assertEquals(CloudArguments.parse(args :+ "--json"), Some(Left("Unknown option: --json")))
    }
  }

  test("other commands are not for Marcel Cloud") {
    assertEquals(parse("app", "verify"), None)
    assertEquals(parse("token"), None)
    assertEquals(parse(), None)
  }

  test("token revoke needs an ID") {
    val idNeeded = Some(Left("marcel token revoke needs the ID that marcel token list shows."))
    assertEquals(parse("token", "revoke"), idNeeded)
    assertEquals(parse("token", "revoke", "--all"), idNeeded)
  }

  test("token create reads its reach, name and expiry, and has defaults for the last two") {
    val shop = TokenScope.App(
      CloudAppSlug("shop"),
      NonEmptyList.of(AppPermission.Read, AppPermission.Publish)
    )
    def created(name: String, days: Int, scope: TokenScope) =
      Some(Right(CloudCommand.TokenCreate(NewToken(name, days, scope))))
    assertEquals(
      parse("token", "create", "--app", "shop", "--expires", "30d"),
      created("shop", 30, shop)
    )
    assertEquals(
      parse("token", "create", "--name", "ci", "--account"),
      created("ci", 90, TokenScope.Account)
    )
    assertEquals(
      parse("token", "create", "--account"),
      created("every app", 90, TokenScope.Account)
    )
  }

  test("token create names what is wrong with its options") {
    def refusal(args: String*) = parse("token" :: "create" :: args.toList*)
    assertEquals(refusal(), Some(Left(reachNeeded)))
    assertEquals(refusal("--app", "shop", "--account"), Some(Left(reachNeeded)))
    List("--app", "--name", "--expires").foreach(flag =>
      assertEquals(refusal(flag), Some(Left(s"$flag needs a value.")))
    )
    assertEquals(refusal("--json"), Some(Left("Unknown option: --json")))
    List("30", "0d", "366d", "xd").foreach(value =>
      assertEquals(
        refusal("--account", "--expires", value),
        Some(Left(s"--expires needs a number of days from 1d to 365d, not '$value'."))
      )
    )
  }

  test("the steps of a cloud deploy read an absolute workspace") {
    val here = Path.of("").toAbsolutePath
    assertEquals(
      parse("cloud", "prepare", "--workspace", "shop", "--name", "loja"),
      Some(Right(CloudCommand.AppPrepare(here.resolve("shop"), Some(CloudAppSlug("loja")))))
    )
    assertEquals(
      parse("cloud", "publish", "--workspace", "/shop", "--bundle", "/tmp/app.tar.gz"),
      Some(Right(CloudCommand.AppPublish(Path.of("/shop"), Path.of("/tmp/app.tar.gz"))))
    )
    assertEquals(parse("cloud", "publish"), Some(Left("marcel cloud publish needs --bundle.")))
    assertEquals(
      parse("cloud", "prepare", "--name"),
      Some(Left("Unknown option, or one without a value: --name"))
    )
  }
