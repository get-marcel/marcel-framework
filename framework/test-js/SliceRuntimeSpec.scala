package marcel.test

import marcel.core.*
import marcel.read.*
import marcel.sync.*
import marcel.platform.*
import munit.FunSuite

class SliceRuntimeSpec extends FunSuite:

  private val postEntity = EntityName("post")
  private val topicKey: CoveringKey.ByRef = CoveringKey.ByRef(postEntity, "topicId", Ref("topic-a"))
  private val otherTopicKey: CoveringKey.ByRef =
    CoveringKey.ByRef(postEntity, "topicId", Ref("topic-b"))
  private val latestKey: CoveringKey.Latest = CoveringKey.Latest(postEntity, 20)
  private val unsynced = ClientSync.State.empty[Unit](SyncIdentity("spec"))
  private val session = unsynced.session

  override def beforeEach(context: BeforeEach): Unit =
    SliceRuntime.reset(session)
    SliceRuntime.sync(unsynced, CoverState.empty)

  private def listening(run: (() => Int) => Unit): Unit =
    var calls = 0
    val listener = () => calls += 1
    SliceRuntime.listen(listener)
    try run(() => calls)
    finally SliceRuntime.unlisten(listener)

  test("recordMiss makes the key visible to the next drain"):
    SliceRuntime.recordMiss(topicKey)
    assertEquals(SliceRuntime.drain(session).misses, List(topicKey))

  test("recordMiss accumulates distinct keys across calls"):
    SliceRuntime.recordMiss(topicKey)
    SliceRuntime.recordMiss(otherTopicKey)
    SliceRuntime.recordMiss(latestKey)
    assertEquals(
      SliceRuntime.drain(session).misses.toSet,
      Set[CoveringKey](topicKey, otherTopicKey, latestKey)
    )

  test("recordMiss deduplicates the same key — one subscription per key, not per read"):
    SliceRuntime.recordMiss(topicKey)
    SliceRuntime.recordMiss(topicKey)
    SliceRuntime.recordMiss(topicKey)
    assertEquals(SliceRuntime.drain(session).misses, List(topicKey))

  test("recordMiss skips a key the mirrored session already asked for"):
    val demanded = ClientSync.transition(unsynced, session, ClientSync.Event.Demand(Set(topicKey)))
    SliceRuntime.sync(demanded.state, CoverState.empty)
    SliceRuntime.recordMiss(topicKey)
    SliceRuntime.recordMiss(otherTopicKey)
    assertEquals(SliceRuntime.drain(session).misses, List(otherTopicKey))

  test("a drained miss is not reported twice"):
    SliceRuntime.recordMiss(topicKey)
    assertEquals(SliceRuntime.drain(session).misses, List(topicKey))
    assertEquals(SliceRuntime.drain(session).misses, Nil)

  test("several misses before a drain wake the listener once"):
    listening { calls =>
      SliceRuntime.recordMiss(topicKey)
      SliceRuntime.recordMiss(otherTopicKey)
      SliceRuntime.recordMiss(latestKey)
      assertEquals(calls(), 1)
      assertEquals(SliceRuntime.drain(session).misses.size, 3)
      SliceRuntime.recordMiss(topicKey)
      assertEquals(calls(), 2)
    }

  test("a listener learns of misses recorded before it listened"):
    SliceRuntime.recordMiss(topicKey)
    listening(calls => assertEquals(calls(), 1))

  test("removing a listener that was replaced keeps its replacement"):
    var replacementCalls = 0
    val replaced = () => ()
    val replacement = () => replacementCalls += 1
    SliceRuntime.listen(replaced)
    SliceRuntime.listen(replacement)
    SliceRuntime.unlisten(replaced)
    SliceRuntime.recordMiss(topicKey)
    SliceRuntime.unlisten(replacement)
    assertEquals(replacementCalls, 1)

  test("sync replaces the covering state wholesale — it never merges with the previous one"):
    SliceRuntime.sync(unsynced, CoverState.empty.add(topicKey, exhausted = false))
    assert(SliceRuntime.covered(topicKey))
    SliceRuntime.sync(unsynced, CoverState.empty.add(otherTopicKey, exhausted = false))
    assert(!SliceRuntime.covered(topicKey), "the previous cover must not survive a resync")
    assert(SliceRuntime.covered(otherTopicKey))

  test("covered answers false for a key no sync ever announced"):
    assert(!SliceRuntime.covered(latestKey))
