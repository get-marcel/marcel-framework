package marcel.test

import java.time.Instant

import marcel.runtime.IncidentRing
import munit.FunSuite

/** The runtime incident ring: bounded, deduped by `(kind, name, message)`, monotonic cursor,
  * `since` semantics, and field truncation — the properties that keep a hot-looping handler from
  * flooding memory or the agent's prompt.
  */
class IncidentRingSpec extends FunSuite:

  test("record + since: entries come back oldest-first with a monotonic cursor"):
    val ring = new IncidentRing()
    ring.record("handler", "CreateThing", "boom", at = Instant.ofEpochMilli(1L))
    ring.record("query", "ListThings", "kapow", at = Instant.ofEpochMilli(2L))
    val (cursor, entries) = ring.since(0L)
    assertEquals(cursor, 2L)
    assertEquals(entries.map(_.name), List("CreateThing", "ListThings"))
    assertEquals(entries.map(_.cursor), List(1L, 2L))
    assert(entries.map(_.cursor) == entries.map(_.cursor).sorted, "oldest-first")

  test("since filters strictly: a consumed cursor yields only later entries, then nothing"):
    val ring = new IncidentRing()
    ring.record("handler", "A", "a")
    val (c1, first) = ring.since(0L)
    assertEquals(first.size, 1)
    ring.record("handler", "B", "b")
    val (c2, second) = ring.since(c1)
    assert(c2 > c1, "cursor advances")
    assertEquals(second.map(_.name), List("B"))
    val (c3, third) = ring.since(c2)
    assertEquals(c3, c2)
    assertEquals(third, Nil)

  test("dedupe by (kind, name, message): repeats collapse into one entry with a fresh cursor"):
    val ring = new IncidentRing()
    ring.record("handler", "CreateThing", "boom", at = Instant.ofEpochMilli(1L))
    val (afterFirst, _) = ring.since(0L)
    ring.record("handler", "CreateThing", "boom", at = Instant.ofEpochMilli(5L))
    ring.record("handler", "CreateThing", "boom", at = Instant.ofEpochMilli(9L))
    val (cursor, entries) = ring.since(0L)
    assertEquals(entries.size, 1)
    val e = entries.head
    assertEquals(e.count, 3)
    assertEquals(e.firstAt, Instant.ofEpochMilli(1L))

    assertEquals(e.lastAt, Instant.ofEpochMilli(9L))

    // Re-minted under a fresh cursor, so a poller past the first occurrence still sees it.
    assert(e.cursor > afterFirst, "dedupe re-mints the entry under a fresh cursor")
    assertEquals(cursor, e.cursor)
    // Same name but a different message is a DIFFERENT incident.
    ring.record("handler", "CreateThing", "other failure")
    assertEquals(ring.since(0L)._2.size, 2)

  test("dedupe re-mint is visible to a since-cursor poller"):
    val ring = new IncidentRing()
    ring.record("handler", "A", "boom")
    val (seen, _) = ring.since(0L)
    ring.record("handler", "A", "boom")
    val (_, fresh) = ring.since(seen)
    assertEquals(fresh.map(_.name), List("A"))
    assertEquals(fresh.head.count, 2)

  test("bounded: the ring never exceeds its capacity, oldest entries fall off"):
    val ring = new IncidentRing(capacity = 5)
    (1 to 20).foreach(i =>
      ring.record("handler", s"H$i", "boom", at = Instant.ofEpochMilli(i.toLong))
    )
    val (cursor, entries) = ring.since(0L)
    assertEquals(cursor, 20L)
    assertEquals(entries.size, 5)
    assertEquals(entries.map(_.name), List("H16", "H17", "H18", "H19", "H20"))

  test("hot loop: a repeating failure stays ONE bounded entry regardless of volume"):
    val ring = new IncidentRing(capacity = 5)
    (1 to 1000).foreach(i =>
      ring.record("handler", "Hot", "boom", at = Instant.ofEpochMilli(i.toLong))
    )
    val (_, entries) = ring.since(0L)
    assertEquals(entries.size, 1)
    assertEquals(entries.head.count, 1000)

  test("truncation: name/message/detail are bounded on record"):
    val ring = new IncidentRing()
    ring.record("client", "n" * 10_000, "m" * 10_000, Some("d" * 100_000))
    val e = ring.since(0L)._2.head
    assert(e.name.length <= 300, s"name length ${e.name.length}")
    assert(e.message.length <= 500, s"message length ${e.message.length}")
    assert(e.detail.exists(_.length <= 4000), s"detail length ${e.detail.map(_.length)}")

  test("dedupe keys on the TRUNCATED message, so over-long variants still collapse"):
    val ring = new IncidentRing()
    ring.record("client", "page", "m" * 10_000)
    ring.record("client", "page", "m" * 10_000)
    assertEquals(ring.since(0L)._2.size, 1)
    assertEquals(ring.since(0L)._2.head.count, 2)

  test("bootId is distinct across rings"):
    val a = new IncidentRing()
    val b = new IncidentRing()
    assertNotEquals(a.bootId, b.bootId)

  test("record is thread-safe: concurrent recorders never lose counts"):
    val ring = new IncidentRing(capacity = 10)
    val threads = (1 to 8).map { _ =>
      new Thread(() => (1 to 500).foreach(_ => ring.record("handler", "Concurrent", "boom")))
    }
    threads.foreach(_.start())
    threads.foreach(_.join())
    val (cursor, entries) = ring.since(0L)
    assertEquals(cursor, 4000L)
    assertEquals(entries.size, 1)
    assertEquals(entries.head.count, 4000)
