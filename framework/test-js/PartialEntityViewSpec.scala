package marcel.test

import java.time.Instant

import io.circe.syntax.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.read.*
import marcel.sync.*
import marcel.runtime.*
import munit.FunSuite

/** Client-side contract of `@unbounded` entities: the narrowed `TypedDb` surface (slice accessors
  * only — full scans don't compile), `Slice.Pending` vs `Ready` driven by the `ClientSlices`
  * covering state, and miss recording for the shell's demand loop.
  */
class PartialEntityViewSpec extends FunSuite:

  case class Topic(
      id: RefTo[Topic],
      createdAt: Instant,
      updatedAt: Instant,
      title: String
  ) extends Entity[Topic] derives MarcelCodec, MarcelEntity

  @unbounded
  case class Post(
      id: RefTo[Post],
      createdAt: Instant,
      updatedAt: Instant,
      topicId: RefTo[Topic],
      body: String
  ) extends Entity[Post] derives MarcelCodec, MarcelEntity:
    def topic(using db: TypedDb[Any]): Option[Topic] = topicId.resolve

  type Schema = (topics: Topic, posts: Post)

  private val postEntity = EntityName("post")
  private val unsynced = ClientSync.State.empty[Unit](SyncIdentity("spec"))
  private val topicA = RefTo[Topic]("topic-a")
  private val topicB = RefTo[Topic]("topic-b")

  private def post(
      ref: String,
      topic: RefTo[Topic],
      body: String,
      createdAt: Long
  ): (Ref, EntityInstance) =
    Ref(ref) -> Map(
      "id" -> ref.asJson,
      "createdAt" -> createdAt.asJson,
      "updatedAt" -> createdAt.asJson,
      EntityRecord.CreatedAtField -> createdAt.asJson,
      "topicId" -> topic.value.asJson,
      "body" -> body.asJson
    )

  private def db(posts: (Ref, EntityInstance)*): TypedDb[Schema] =
    TypedDb.detached[Schema](Map(postEntity -> posts.toMap))

  override def beforeEach(context: BeforeEach): Unit =
    ClientSlices.sync(unsynced, CoverState.empty)
    val _ = ClientSlices.drain(ClientSync.SessionGeneration(0)).misses

  test("uncovered slice reads answer Pending and record the miss"):
    val view = db(post("p1", topicA, "one", 1L))
    val slice = view.posts.referencing(_.topicId, topicA)
    assertEquals(slice, Slice.Pending)
    assertEquals(
      ClientSlices.drain(ClientSync.SessionGeneration(0)).misses,
      List(CoveringKey.ByRef(postEntity, "topicId", topicA.toRef))
    )

  test("covered ByRef slice answers Ready with only the matching rows, createdAt ascending"):
    ClientSlices.sync(
      unsynced,
      CoverState.empty
        .add(CoveringKey.ByRef(postEntity, "topicId", topicA.toRef), exhausted = false)
    )
    val view = db(
      post("p2", topicA, "two", 2L),
      post("p1", topicA, "one", 1L),
      post("px", topicB, "other", 3L)
    )
    val slice = view.posts.referencing(_.topicId, topicA)
    assertEquals(slice.fold(List.empty[String])(_.map(_.body)), List("one", "two"))
    assertEquals(
      ClientSlices.drain(ClientSync.SessionGeneration(0)).misses,
      Nil,
      "covered reads record no misses"
    )

  test("latest(n) is covered by a wider hydrated window or exhaustion"):
    val view = db(
      post("p1", topicA, "one", 1L),
      post("p2", topicA, "two", 2L),
      post("p3", topicA, "three", 3L)
    )
    ClientSlices.sync(
      unsynced,
      CoverState.empty.add(CoveringKey.Latest(postEntity, 10), exhausted = false)
    )
    assertEquals(
      view.posts.latest(2).fold(List.empty[String])(_.map(_.body)),
      List("three", "two"),
      "newest first"
    )
    // Wider than covered, not exhausted → Pending + miss.
    assertEquals(view.posts.latest(20), Slice.Pending)
    assertEquals(
      ClientSlices.drain(ClientSync.SessionGeneration(0)).misses,
      List(CoveringKey.Latest(postEntity, 20))
    )
    // Exhausted entity answers any window.
    ClientSlices.sync(
      unsynced,
      CoverState.empty.add(CoveringKey.Latest(postEntity, 1), exhausted = true)
    )
    assertEquals(view.posts.latest(50).isReady, true)

  test("find(ref): local row answers Found immediately and still requests freshness coverage"):
    val view = db(post("p1", topicA, "one", 1L))
    val found = view.posts.find(RefTo[Post]("p1"))
    assertEquals(found.toOption.map(_.body), Some("one"))
    assertEquals(
      ClientSlices.drain(ClientSync.SessionGeneration(0)).misses,
      List(CoveringKey.Row(postEntity, Ref("p1"))),
      "present-but-uncovered row subscribes in the background"
    )

  test("find(ref): absent row is Pending until covered, Absent after"):
    val view = db()
    assertEquals(view.posts.find(RefTo[Post]("ghost")), SliceOne.Pending)
    ClientSlices.sync(
      unsynced,
      CoverState.empty.add(CoveringKey.Row(postEntity, Ref("ghost")), exhausted = false)
    )
    assertEquals(view.posts.find(RefTo[Post]("ghost")), SliceOne.Absent)

  test("duplicate misses in one render are recorded once"):
    val view = db()
    assertEquals(view.posts.referencing(_.topicId, topicA), Slice.Pending)
    assertEquals(view.posts.referencing(_.topicId, topicA), Slice.Pending)
    assertEquals(ClientSlices.drain(ClientSync.SessionGeneration(0)).misses.size, 1)

  test("latest(n) clamps absurd windows to MaxLatestWindow"):
    val view = db()
    assertEquals(view.posts.latest(Int.MaxValue), Slice.Pending)
    assertEquals(
      ClientSlices.drain(ClientSync.SessionGeneration(0)).misses,
      List(CoveringKey.Latest(postEntity, CoveringKey.MaxLatestWindow)),
      "the minted key (and thus the subscription) must carry the clamped window"
    )

  test("full scans on a partial entity do not compile on the client"):
    val errors = compileErrors(
      """val view = db(); view.posts.all"""
    )
    assert(
      errors.nonEmpty,
      "`.all` must not exist on the client view of a @unbounded entity"
    )
    val whereErrors = compileErrors(
      """val view = db(); view.posts.where(_.body == "x")"""
    )
    assert(whereErrors.nonEmpty, "`.where` must not exist either")

  test("instant entities keep the full client API"):
    val view = TypedDb.detached[Schema](Map.empty)
    assertEquals(view.topics.all, Nil)
