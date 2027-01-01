// fs2 shows the chunk in a stream only to code in its own package.
package fs2
package marcelbridge

import cats.effect.IO

object StrictBody:
  private val Output: Class[?] = Pull.output(Chunk.singleton(0.toByte)).getClass

  /** The bytes of a body that is one chunk in memory, or `None` when it must run. */
  def of(body: Stream[IO, Byte]): Option[Chunk[Byte]] =
    if body eq Stream.empty then Some(Chunk.empty)
    else
      body.underlying match
        case output: Product if output.getClass eq Output =>
          Some(output.productElement(0).asInstanceOf[Chunk[Byte]])
        case _ => None
