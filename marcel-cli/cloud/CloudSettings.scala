package marcel.cli.cloud

import marcel.cli.env.CliEnv

import java.nio.file.Path

/** What the environment says about Marcel Cloud. */
final case class CloudSettings(
    address: Option[CloudAddress],
    token: Option[CloudToken],
    credentialFile: Path
)

object CloudSettings:
  def fromEnvironment(read: CliEnv.Read = CliEnv.fromProcess): Either[CloudFailure, CloudSettings] =
    val address = CliEnv.cloudUrl(read) match
      case None => Right(None)
      case Some(text) =>
        CloudAddress.parse(text).toRight(CloudFailure.BadAddress(text)).map(Some(_))
    address.map(
      CloudSettings(
        _,
        CliEnv.cloudToken(read).map(CloudToken(_)),
        CliEnv.marcelHome(read).resolve("cloud-credential.json")
      )
    )
