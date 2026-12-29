package marcel.runtime.store

import io.circe.Codec

/** Where the other machines of the same app reach this one: `flyMachineId` names it to the Fly
  * proxy, and `url` is its own address on the app's private network.
  */
final case class MachineAddress(flyMachineId: String, url: String) derives Codec.AsObject
