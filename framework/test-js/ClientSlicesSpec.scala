package marcel.test

import marcel.core.*
import marcel.read.*
import marcel.sync.*
import marcel.runtime.*
import munit.FunSuite

class ClientSlicesSpec extends FunSuite:

  private val postEntity = EntityName("post")
  private val topicKey: CoveringKey.ByRef = CoveringKey.ByRef(postEntity, "topicId", Ref("topic-a"))
  private val otherTopicKey: CoveringKey.ByRef =
    CoveringKey.ByRef(postEntity, "topicId", Ref("topic-b"))
  private val latestKey: CoveringKey.Latest = CoveringKey.Latest(postEntity, 20)
  private val unsynced = ClientSync.State.empty[Unit](SyncIdentity("spec"))
  private val session = unsynced.session

  override def beforeEach(context: BeforeEach): Unit =
    ClientSlices.reset(session)
    ClientSlices.sync(unsynced, CoverState.empty)

  private def listening(run: (() => Int) => Unit): Unit =
    var calls = 0
    val listener = () => calls += 1
    ClientSlices.listen(listener)
    try run(() => calls)
    finally ClientSlices.unlisten(listener)

  test("recordMiss makes the key visible to the next drain"):
    ClientSlices.recordMiss(topicKey)
    assertEquals(ClientSlices.drain(session).misses, List(topicKey))

  test("recordMiss accumulates distinct keys across calls"):
    ClientSlices.recordMiss(topicKey)
    ClientSlices.recordMiss(otherTopicKey)
    ClientSlices.recordMiss(latestKey)
    assertEquals(
      ClientSlices.drain(session).misses.toSet,
      Set[CoveringKey](topicKey, otherTopicKey, latestKey)
    )

  test("recordMiss deduplicates the same key — one subscription per key, not per read"):
    ClientSlices.recordMiss(topicKey)
    ClientSlices.recordMiss(topicKey)
    ClientSlices.recordMiss(topicKey)
    assertEquals(ClientSlices.drain(session).misses, List(topicKey))

  test("recordMiss skips a key the mirrored session already asked for"):
    val demanded = ClientSync.transition(unsynced, session, ClientSync.Event.Demand(Set(topicKey)))
    ClientSlices.sync(demanded.state, CoverState.empty)
    ClientSlices.recordMiss(topicKey)
    ClientSlices.recordMiss(otherTopicKey)
    assertEquals(ClientSlices.drain(session).misses, List(otherTopicKey))

  test("a drained miss is not reported twice"):
    ClientSlices.recordMiss(topicKey)
    assertEquals(ClientSlices.drain(session).misses, List(topicKey))
    assertEquals(ClientSlices.drain(session).misses, Nil)

  test("several misses before a drain wake the listener once"):
    listening { calls =>
      ClientSlices.recordMiss(topicKey)
      ClientSlices.recordMiss(otherTopicKey)
      ClientSlices.recordMiss(latestKey)
      assertEquals(calls(), 1)
      assertEquals(ClientSlices.drain(session).misses.size, 3)
      ClientSlices.recordMiss(topicKey)
      assertEquals(calls(), 2)
    }

  test("a listener learns of misses recorded before it listened"):
    ClientSlices.recordMiss(topicKey)
    listening(calls => assertEquals(calls(), 1))

  test("removing a listener that was replaced keeps its replacement"):
    var replacementCalls = 0
    val replaced = () => ()
    val replacement = () => replacementCalls += 1
    ClientSlices.listen(replaced)
    ClientSlices.listen(replacement)
    ClientSlices.unlisten(replaced)
    ClientSlices.recordMiss(topicKey)
    ClientSlices.unlisten(replacement)
    assertEquals(replacementCalls, 1)

  test("sync replaces the covering state wholesale — it never merges with the previous one"):
    ClientSlices.sync(unsynced, CoverState.empty.add(topicKey, exhausted = false))
    assert(ClientSlices.covered(topicKey))
    ClientSlices.sync(unsynced, CoverState.empty.add(otherTopicKey, exhausted = false))
    assert(!ClientSlices.covered(topicKey), "the previous cover must not survive a resync")
    assert(ClientSlices.covered(otherTopicKey))

  test("covered answers false for a key no sync ever announced"):
    assert(!ClientSlices.covered(latestKey))

  test("a view is settled unless it read what the server has yet to send"):
    assertEquals(ClientSlices.settled("page"), Some("page"))
    def reading(): String =
      ClientSlices.recordMiss(topicKey)
      "partial page"
    assertEquals(ClientSlices.settled(reading()), None)
    val demanded = ClientSync.transition(unsynced, session, ClientSync.Event.Demand(Set(topicKey)))
    ClientSlices.sync(demanded.state, CoverState.empty)
    assertEquals(ClientSlices.settled(reading()), None)
    assertEquals(ClientSlices.settled("page"), Some("page"))
