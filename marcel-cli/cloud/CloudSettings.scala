package marcel.cli.cloud

import cats.syntax.all.*
import marcel.cli.env.CliEnv

import java.nio.file.Path

/** Without a chosen `address`, a saved sign-in goes to the address that issued it, while a login
  * and `token` go to [[CloudAddress.Default]].
  */
final case class CloudSettings(
    address: Option[CloudAddress],
    token: Option[CloudToken],
    credentialFile: Path
)

object CloudSettings:
  def fromEnvironment(read: CliEnv.Read = CliEnv.fromProcess): Either[CloudFailure, CloudSettings] =
    for
      address <- CliEnv
        .cloudUrl(read)
        .traverse(text => CloudAddress.parse(text).toRight(CloudFailure.BadAddress(text)))
      token <- CliEnv
        .cloudToken(read)
        .traverse(text => CloudToken.parse(text).toRight(CloudFailure.BadEnvironmentToken))
    yield CloudSettings(
      address,
      token,
      CliEnv.marcelHome(read).resolve("cloud-credential.json")
    )
