package marcel.test

import io.circe.Json
import marcel.core.*
import marcel.read.*
import marcel.sync.*
import munit.FunSuite

class SnapshotIdentityCacheSpec extends FunSuite:

  private val entity = EntityName("member")
  private val otherEntity = EntityName("post")

  private def rows(name: String): Map[Ref, EntityInstance] =
    Map(Ref("m1") -> Map("name" -> Json.fromString(name)))

  private val definitionKey: AnyRef = new Object
  private val otherDefinitionKey: AnyRef = new Object

  test("a second lookup with the same rows instance never recomputes"):
    val cache = new SnapshotIdentityCache[String](4)
    val snapshot = rows("alice")
    var computations = 0
    def lookup(): String =
      cache.getOrCompute(entity, definitionKey, snapshot) {
        computations += 1
        "decoded-alice"
      }
    assertEquals(lookup(), "decoded-alice")
    assertEquals(lookup(), "decoded-alice")
    assertEquals(computations, 1)

  test("a hit returns the very instance that was memoized"):
    val cache = new SnapshotIdentityCache[List[String]](4)
    val snapshot = rows("alice")
    val first = cache.getOrCompute(entity, definitionKey, snapshot)(List("alice"))
    val second = cache.getOrCompute(entity, definitionKey, snapshot)(List("alice"))
    assert(first eq second)

  test("an equal-but-distinct rows map is a MISS — the key is identity, not content"):
    val cache = new SnapshotIdentityCache[String](4)
    val snapshot = rows("alice")
    val equalCopy = scala.collection.immutable.HashMap.from(snapshot)
    assertEquals(equalCopy, snapshot)
    assert(!(equalCopy eq snapshot))
    var computations = 0
    def lookup(current: Map[Ref, EntityInstance]): String =
      cache.getOrCompute(entity, definitionKey, current) {
        computations += 1
        "decoded"
      }
    val _ = lookup(snapshot)
    val _ = lookup(equalCopy)
    assertEquals(computations, 2)

  test("two definition keys over the same rows never share an entry"):
    val cache = new SnapshotIdentityCache[String](4)
    val snapshot = rows("alice")
    assertEquals(
      cache.getOrCompute(entity, definitionKey, snapshot)("under-first-def"),
      "under-first-def"
    )
    assertEquals(
      cache.getOrCompute(entity, otherDefinitionKey, snapshot)("under-second-def"),
      "under-second-def"
    )
    assertEquals(
      cache.getOrCompute(entity, definitionKey, snapshot)("recomputed"),
      "under-first-def"
    )

  test("entries of different entities live in different rings"):
    val cache = new SnapshotIdentityCache[String](1)
    val memberRows = rows("alice")
    val postRows = rows("hello")
    assertEquals(cache.getOrCompute(entity, definitionKey, memberRows)("members"), "members")
    assertEquals(cache.getOrCompute(otherEntity, definitionKey, postRows)("posts"), "posts")
    assertEquals(cache.getOrCompute(entity, definitionKey, memberRows)("recomputed"), "members")

  test("the ring keeps at most maxEntriesPerEntity snapshots and evicts the oldest first"):
    val cache = new SnapshotIdentityCache[String](2)
    val first = rows("first")
    val second = rows("second")
    val third = rows("third")
    assertEquals(cache.getOrCompute(entity, definitionKey, first)("v-first"), "v-first")
    assertEquals(cache.getOrCompute(entity, definitionKey, second)("v-second"), "v-second")
    assertEquals(cache.getOrCompute(entity, definitionKey, third)("v-third"), "v-third")
    assertEquals(cache.getOrCompute(entity, definitionKey, third)("recomputed"), "v-third")
    assertEquals(cache.getOrCompute(entity, definitionKey, second)("recomputed"), "v-second")
    assertEquals(cache.getOrCompute(entity, definitionKey, first)("recomputed"), "recomputed")

  test("eviction is FIFO by insertion, so a hit does not refresh an entry's position"):
    val cache = new SnapshotIdentityCache[String](2)
    val oldest = rows("oldest")
    val middle = rows("middle")
    val newest = rows("newest")
    val _ = cache.getOrCompute(entity, definitionKey, oldest)("v-oldest")
    val _ = cache.getOrCompute(entity, definitionKey, middle)("v-middle")
    assertEquals(cache.getOrCompute(entity, definitionKey, oldest)("recomputed"), "v-oldest")
    val _ = cache.getOrCompute(entity, definitionKey, newest)("v-newest")
    assertEquals(cache.getOrCompute(entity, definitionKey, middle)("recomputed"), "v-middle")
    assertEquals(cache.getOrCompute(entity, definitionKey, oldest)("recomputed"), "recomputed")

  test("a ring of one keeps only the most recent snapshot"):
    val cache = new SnapshotIdentityCache[String](1)
    val first = rows("first")
    val second = rows("second")
    val _ = cache.getOrCompute(entity, definitionKey, first)("v-first")
    val _ = cache.getOrCompute(entity, definitionKey, second)("v-second")
    assertEquals(cache.getOrCompute(entity, definitionKey, second)("recomputed"), "v-second")
    assertEquals(cache.getOrCompute(entity, definitionKey, first)("recomputed"), "recomputed")

  test("an empty rows map is cached like any other — the callers own the empty short-circuit"):
    val cache = new SnapshotIdentityCache[String](4)
    val emptyRows = Map.empty[Ref, EntityInstance]
    var computations = 0
    def lookup(): String =
      cache.getOrCompute(entity, definitionKey, emptyRows) {
        computations += 1
        "empty"
      }
    val _ = lookup()
    val _ = lookup()
    assertEquals(computations, 1)

  test("clear drops every entry so the next lookup recomputes"):
    val cache = new SnapshotIdentityCache[String](4)
    val snapshot = rows("alice")
    assertEquals(cache.getOrCompute(entity, definitionKey, snapshot)("v-first"), "v-first")
    cache.clear()
    assertEquals(cache.getOrCompute(entity, definitionKey, snapshot)("v-second"), "v-second")

  test("DecodedAllCache short-circuits empty rows to Nil without evaluating the computation"):
    var computations = 0
    val decoded = DecodedAllCache.getOrCompute[String](entity, definitionKey, Map.empty) {
      computations += 1
      List.empty
    }
    assertEquals(decoded, Nil)
    assertEquals(computations, 0)

  test("DecodedByRefCache short-circuits empty rows to the empty map"):
    var computations = 0
    val decoded = DecodedByRefCache.getOrCompute[String](entity, definitionKey, Map.empty) {
      computations += 1
      Map.empty
    }
    assertEquals(decoded, Map.empty[Ref, EntityRecord[String]])
    assertEquals(computations, 0)
