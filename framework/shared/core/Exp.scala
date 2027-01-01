package marcel.core

/** Measurement only: turns each candidate change on while the app runs. */
private[marcel] object Exp:
  final val Session = 1
  final val Gzip = 2
  final val Routes = 4
  final val Convert = 8
  final val Log = 16
  final val Origin = 32
  final val Body = 64
  final val Files = 128
  final val Direct = 256
  @volatile var bits: Int = 0
  inline def on(flag: Int): Boolean = (bits & flag) != 0
