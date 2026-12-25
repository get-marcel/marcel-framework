package marcel.test

import cats.effect.IO
import marcel.server.BootstrapTokenSource
import marcel.auth.SecretLoader
import munit.CatsEffectSuite

import java.nio.file.Files

class SecretLoaderSpec extends CatsEffectSuite:

  test("loadBootstrapToken returns the trimmed token from a configured file"):
    for
      path <- IO.blocking(Files.createTempFile("bootstrap-token-present-spec-", ".txt"))
      result <- (for
        _ <- IO.blocking(Files.writeString(path, " configured-token \n"))
        token <- SecretLoader.loadBootstrapToken(BootstrapTokenSource.File(path), Some("example"))
      yield token).guarantee(IO.blocking(Files.deleteIfExists(path)).void)
    yield assertEquals(result, Some("configured-token"))

  test("loadBootstrapToken returns none for an empty token file"):
    for
      path <- IO.blocking(Files.createTempFile("bootstrap-token-empty-spec-", ".txt"))
      result <- (for
        _ <- IO.blocking(Files.writeString(path, "  \n"))
        token <- SecretLoader.loadBootstrapToken(BootstrapTokenSource.File(path), Some("example"))
      yield token).guarantee(IO.blocking(Files.deleteIfExists(path)).void)
    yield assertEquals(result, None)

  test("loadBootstrapToken returns none when the token file cannot be read"):
    for
      directory <- IO.blocking(Files.createTempDirectory("bootstrap-token-missing-spec-"))
      path = directory.resolve("missing-token")
      result <- SecretLoader
        .loadBootstrapToken(BootstrapTokenSource.File(path), Some("example"))
        .guarantee(IO.blocking(Files.deleteIfExists(directory)).void)
    yield assertEquals(result, None)
