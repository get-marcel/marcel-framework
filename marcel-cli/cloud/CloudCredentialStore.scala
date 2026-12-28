package marcel.cli.cloud

import io.circe.parser.decode
import io.circe.syntax.*
import io.circe.{Decoder, Encoder}

import java.io.IOException
import java.nio.charset.CharacterCodingException
import java.nio.file.{Files, NoSuchFileException, Path, StandardCopyOption}
import java.nio.file.attribute.PosixFilePermissions

/** The token `marcel login` got, with the address it belongs to. */
final case class CloudCredential(address: CloudAddress, token: CloudToken):
  def bearer: BearerToken = BearerToken(token, TokenSource.SignIn)

/** Keeps one credential in a file that only its owner can read. */
final class CloudCredentialStore(file: Path):
  import CloudCredentialStore.*

  def read(): Either[CloudFailure, Option[CloudCredential]] =
    try
      (for
        saved <- decode[SavedCredential](Files.readString(file)).toOption
        address <- CloudAddress.parse(saved.url)
      yield CloudCredential(address, saved.token))
        .toRight(CloudFailure.UnreadableCredential(file))
        .map(Some(_))
    catch
      case _: NoSuchFileException => Right(None)
      case _: CharacterCodingException => Left(CloudFailure.UnreadableCredential(file))
      case error: IOException => Left(inaccessible(error))

  /** Finds out whether `write` can work, without changing what is saved. */
  def checkWritable(): Either[CloudFailure, Unit] = withDraft(_ => ())

  def write(credential: CloudCredential): Either[CloudFailure, Unit] =
    withDraft { draft =>
      val saved = SavedCredential(credential.address.value, credential.token)
      Files.writeString(draft, saved.asJson.spaces2): Unit
      Files.move(draft, file, StandardCopyOption.ATOMIC_MOVE): Unit
    }

  def delete(): Either[CloudFailure, Unit] =
    try Right(Files.deleteIfExists(file): Unit)
    catch case error: IOException => Left(inaccessible(error))

  // No other user may read the token, even while it is being written.
  private def withDraft(use: Path => Unit): Either[CloudFailure, Unit] =
    try
      Files.createDirectories(file.getParent): Unit
      val draft = Files.createTempFile(file.getParent, "credential", ".tmp", OwnerOnly)
      try Right(use(draft))
      finally Files.deleteIfExists(draft): Unit
    catch case error: IOException => Left(inaccessible(error))

  private def inaccessible(error: IOException): CloudFailure =
    CloudFailure.InaccessibleCredential(
      file,
      s"${error.getClass.getSimpleName}: ${error.getMessage}"
    )

object CloudCredentialStore:
  private val OwnerOnly =
    PosixFilePermissions.asFileAttribute(PosixFilePermissions.fromString("rw-------"))

  private given Encoder[CloudToken] = Encoder[String].contramap(_.value)

  private final case class SavedCredential(url: String, token: CloudToken)
      derives Decoder,
        Encoder.AsObject
