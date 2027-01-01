package marcel.runtime

import marcel.core.ClientReqId

import java.util.concurrent.atomic.AtomicLongArray
import scala.util.hashing.MurmurHash3

/** Says which `clientReqId`s were never added, in about 10 to 40 bits of memory each.
  *
  * A Bloom filter: [[mayHold]] is true for every added id and, for about one in a hundred, for an
  * id that was not added. It grows by adding a larger section, so `add` never rewrites a bit that a
  * concurrent reader relies on.
  */
private[marcel] final class CommandIdFilter(firstCapacity: Int = 1 << 14):
  import CommandIdFilter.*

  require(firstCapacity > 0, s"filter capacity must be positive, got $firstCapacity")

  // Mutable: a copy per command would cost more than the lookup it saves.
  @volatile private var sections = List(Section(firstCapacity))
  private var addedToNewest = 0

  def add(id: ClientReqId): Unit =
    val hash = hashOf(id)
    synchronized {
      if addedToNewest == sections.head.capacity then
        sections = Section(grownFrom(sections.head.capacity)) :: sections
        addedToNewest = 0
      sections.head.add(hash)
      addedToNewest += 1
    }

  /** False only for an id that was never added. */
  def mayHold(id: ClientReqId): Boolean =
    val hash = hashOf(id)
    sections.exists(_.mayHold(hash))

private[marcel] object CommandIdFilter:
  private val BitsPerId = 10
  private val BitsSetPerId = 7
  private val Growth = 4
  private val MaxCapacity = 1 << 26

  private def grownFrom(capacity: Int): Int =
    (capacity.toLong * Growth).min(MaxCapacity).toInt.max(capacity)

  private def hashOf(id: ClientReqId): Long =
    val low = MurmurHash3.stringHash(id.value)
    val high = MurmurHash3.stringHash(id.value, low)
    (high.toLong << 32) | (low & 0xffffffffL)

  private final class Section(val capacity: Int):
    private val bitCount = capacity.toLong * BitsPerId
    private val words = AtomicLongArray((bitCount / 64 + 1).toInt)

    def add(hash: Long): Unit = bitsOf(hash).foreach { bit =>
      words.accumulateAndGet(wordOf(bit), maskOf(bit), _ | _): Unit
    }

    def mayHold(hash: Long): Boolean =
      bitsOf(hash).forall(bit => (words.get(wordOf(bit)) & maskOf(bit)) != 0L)

    private def bitsOf(hash: Long): Iterator[Long] =
      // An even step would visit fewer bits.
      val step = (hash >>> 32) | 1L
      Iterator.tabulate(BitsSetPerId)(turn => ((hash + turn * step) & Long.MaxValue) % bitCount)

    private def wordOf(bit: Long): Int = (bit / 64).toInt
    private def maskOf(bit: Long): Long = 1L << (bit % 64)
