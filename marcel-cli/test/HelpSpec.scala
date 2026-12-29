package marcel.cli

import marcel.cli.cloud.{CloudAddress, CloudArguments, CloudCommand}
import marcel.cli.dev.DevServer
import munit.FunSuite

import java.nio.file.{Files, Path}

class HelpSpec extends FunSuite:

  private def help(topic: String): String =
    Files.readString(Path.of(s"marcel-cli/help/$topic.txt"))

  test("every command a hint names has its help") {
    val sharedTopics = Map("logout" -> "login", "whoami" -> "login")
    Main.Arguments.commandsWithHelp.foreach { command =>
      val text = help(sharedTopics.getOrElse(command, command))
      assert(text.contains(s"marcel $command"), s"no help for marcel $command")
    }
  }

  test("the help states the defaults the commands use") {
    assert(help("login").contains(s"than ${CloudAddress.Default.value}."))
    assert(help("dev").contains(s"(default: ${DevServer.DefaultPort})"))
    CloudArguments.parse(List("token", "create", "--account")) match
      case Some(Right(CloudCommand.TokenCreate(token))) =>
        assert(help("token").contains(s"(default: ${token.expiresInDays}d)"))
      case other => fail(s"expected a token, got $other")
  }
