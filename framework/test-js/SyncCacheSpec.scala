package marcel.test

import cats.effect.IO
import marcel.sync.*
import marcel.runtime.db.SyncCacheRepo
import scala.scalajs.js
import munit.FunSuite
import cats.effect.unsafe.implicits.global
import java.util.concurrent.atomic.AtomicInteger

class SyncCacheSpec extends FunSuite:

  test("no stored user hint partitions the cache as anonymous"):
    assertEquals(SyncIdentity.of(None).value, "anon")

  test("an empty stored user hint is treated as no hint, not as a distinct viewer"):
    assertEquals(SyncIdentity.of(Some("")).value, "anon")

  test("identity is stable for the same hint — a reload reads its own record back"):
    assertEquals(
      SyncIdentity.of(Some("user-ada")),
      SyncIdentity.of(Some("user-ada"))
    )

  test("different user hints partition into different records"):
    assertNotEquals(
      SyncIdentity.of(Some("hint-for-ada")),
      SyncIdentity.of(Some("hint-for-bob"))
    )

  test("a real identity is never the anonymous partition"):
    assertNotEquals(SyncIdentity.of(Some("hint-for-ada")).value, "anon")

  test("identity retains both hash halves"):
    val id = SyncIdentity.of(Some("hint-for-ada"))
    val halves = id.value.split(':').toList
    assertEquals(halves.length, 2, s"expected two hash halves in '$id'")
    assert(halves.forall(_.nonEmpty), s"both halves must be non-empty in '$id'")

  test("persistence without IndexedDB never forces the historical record"):
    val forced = new AtomicInteger()
    val ignored = SyncCacheRepo.persist[Boolean] {
      val _ = forced.incrementAndGet()
      throw IllegalStateException("the unavailable store must not force this record")
    }
    ignored.map(_ => assertEquals(forced.get(), 0)).unsafeToFuture()

  test("a cache read constructed before clear never opens the replacement generation"):
    val globalThis = js.Dynamic.global.globalThis
    val previous = globalThis.selectDynamic("indexedDB")
    val previousWindow = globalThis.selectDynamic("window")
    val opens = new AtomicInteger()
    val rejectedOpen = js.Dynamic.literal(
      open = (
          (_: String, _: Int) =>
            val _ = opens.incrementAndGet()
            throw IllegalStateException("a stale read must not touch the replacement store")
      ): js.Function2[String, Int, js.Dynamic]
    )
    val oldRead =
      SyncCacheRepo.load[Boolean](SyncIdentity.of(None), SyncSchemaHash("schema"))
    IO {
      globalThis.updateDynamic("window")(
        js.Dynamic.literal(
          document = js.Dynamic.literal(baseURI = "http://app.test/")
        )
      )
      globalThis.updateDynamic("indexedDB")(rejectedOpen)
      SyncCacheRepo.clear()
      assertEquals(opens.get(), 1, "clear must reach the IndexedDB boundary")
      opens.set(0)
    }.flatMap(_ => oldRead)
      .map { result =>
        assertEquals(result, None)
        assertEquals(opens.get(), 0)
      }
      .guarantee(IO {
        SyncCacheRepo.clear()
        globalThis.updateDynamic("indexedDB")(previous)
        globalThis.updateDynamic("window")(previousWindow)
      })
      .unsafeToFuture()
