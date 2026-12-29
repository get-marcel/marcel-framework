package marcel.runtime.store

import io.circe.{Codec, Decoder, Encoder}

/** The name the Fly proxy knows a machine by. */
opaque type FlyMachineId = String

object FlyMachineId:
  def apply(id: String): FlyMachineId = id
  extension (id: FlyMachineId) def value: String = id

  given Encoder[FlyMachineId] = Encoder.encodeString
  given Decoder[FlyMachineId] = Decoder.decodeString

/** A machine of the app and its own `url` on the app's private network. */
final case class MachineAddress(flyMachineId: FlyMachineId, url: String) derives Codec.AsObject:
  def isSameMachine(other: MachineAddress): Boolean = flyMachineId == other.flyMachineId
