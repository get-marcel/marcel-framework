package marcel.auth

import cats.effect.IO
import marcel.runtime.MarcelLog
import marcel.server.{AuthSecretSource, BootstrapTokenSource}

import java.nio.file.Files
import java.security.SecureRandom
import java.util.Base64

object SecretLoader:

  /** Read failures are logged and leave bootstrap disabled. */
  def loadBootstrapToken(
      source: BootstrapTokenSource,
      appName: Option[String]
  ): IO[Option[String]] =
    source match
      case BootstrapTokenSource.Inline(token) => IO.pure(Some(token))
      case BootstrapTokenSource.Absent => IO.pure(None)
      case BootstrapTokenSource.File(path) =>
        IO.blocking(Files.readString(path).trim)
          .flatMap { token =>
            if token.nonEmpty then IO.pure(Some(token))
            else
              MarcelLog
                .line(
                  appName,
                  "WARN: bootstrap token file is empty; bootstrap remains disabled"
                )
                .attempt
                .as(Option.empty[String])
          }
          .handleErrorWith { error =>
            val detail =
              s"${error.getClass.getSimpleName}: ${Option(error.getMessage).getOrElse("")}"
            MarcelLog
              .line(
                appName,
                s"WARN: bootstrap token file could not be read error=$detail; " +
                  "bootstrap remains disabled"
              )
              .attempt
              .map(_ => Option.empty[String])
          }

  /** The ephemeral fallback generates a random 64-byte secret + WARN log: JWTs signed in this run
    * won't validate after restart. Acceptable for tests / single-app dev mode; loud enough to catch
    * in production-ish setups.
    */
  def load(appName: Option[String], source: AuthSecretSource): IO[Array[Byte]] =
    source match
      case AuthSecretSource.Inline(base64) =>
        IO.delay(Base64.getDecoder.decode(base64))
      case AuthSecretSource.File(path) =>
        IO.blocking(Files.readAllBytes(path))
      case AuthSecretSource.Ephemeral =>
        for
          _ <- MarcelLog.line(
            appName,
            s"WARN: no ${AuthSecretSource.EnvSecret} or ${AuthSecretSource.EnvSecretPath} set; " +
              "generating ephemeral random JWT secret. " +
              "Tokens issued this run will not validate after restart."
          )
          bytes <- IO.delay {
            val secret = new Array[Byte](64)
            new SecureRandom().nextBytes(secret)
            secret
          }
        yield bytes
