package marcel.cli.cloud

import io.circe.parser.decode
import io.circe.syntax.*
import io.circe.Codec

import java.nio.file.{Files, Path, StandardCopyOption}
import java.nio.file.attribute.PosixFilePermissions

/** The token `marcel login` got, with the address it belongs to. */
final case class CloudCredential(address: CloudAddress, token: CloudToken)

/** Keeps one credential in a file that only its owner can read. */
final class CloudCredentialStore(file: Path):
  import CloudCredentialStore.*

  def read(): Either[CloudFailure, Option[CloudCredential]] =
    if Files.notExists(file) then Right(None)
    else
      (for
        saved <- decode[SavedCredential](Files.readString(file)).toOption
        address <- CloudAddress.parse(saved.url)
      yield CloudCredential(address, CloudToken(saved.token)))
        .toRight(CloudFailure.UnreadableCredential(file))
        .map(Some(_))

  def write(credential: CloudCredential): Unit =
    Files.createDirectories(file.getParent): Unit
    // The file is private from its creation, and the move replaces it whole.
    val draft = Files.createTempFile(file.getParent, "credential", ".tmp", OwnerOnly)
    try
      val saved = SavedCredential(credential.address.value, credential.token.value)
      Files.writeString(draft, saved.asJson.spaces2): Unit
      Files.move(draft, file, StandardCopyOption.ATOMIC_MOVE): Unit
    finally Files.deleteIfExists(draft): Unit

  def delete(): Unit = Files.deleteIfExists(file): Unit

object CloudCredentialStore:
  private val OwnerOnly =
    PosixFilePermissions.asFileAttribute(PosixFilePermissions.fromString("rw-------"))

  private final case class SavedCredential(url: String, token: String) derives Codec.AsObject
