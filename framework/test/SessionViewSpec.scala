package marcel.test

import java.time.Instant

import io.circe.syntax.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.sync.*
import munit.FunSuite

class SessionViewSpec extends FunSuite:

  private case class Post(id: RefTo[Post], createdAt: Instant, updatedAt: Instant, isOpen: Boolean)
      extends Entity[Post] derives MarcelCodec, MarcelEntity

  private val post = MarcelEntity.of[Post]
  private val ref = Ref("post-1")
  private val defs: Map[EntityName, EntityDef[?]] = Map(post.name -> post)

  private object OpenPosts extends ReadPolicy[Any]:
    type AuthContext = Unit
    def buildAuthContext(actor: Option[User])(using db: TypedDb[Any]): Unit = ()
    def rules: ReadRules[Any, Unit] = ReadRules.unsafePartial[Any, Unit](
      ReadRuleEntry.of[Any, Unit, Post](ReadPredicate.where[Any, Unit, Post](_.isOpen))
    )

  private def state(revision: Int, isOpen: Boolean): PublishedState =
    val row = Post(RefTo[Post](ref.value), Instant.EPOCH, Instant.EPOCH, isOpen)
    PublishedState(
      CommittedState(
        Map(post.name -> Map(ref -> row.asJson.asObject.get.toMap)),
        EventId(s"cursor-$revision"),
        None
      ),
      PublishedPosition(
        "runtime",
        Iterator.iterate(PublishedRevision.zero)(_.next).drop(revision).next()
      )
    )

  private def publication(before: PublishedState, after: PublishedState): PublishedCommit =
    val changed = Event.FieldUpdated(
      EventEnvelope(after.cursor, Instant.EPOCH, TxnId("transaction")),
      post.name,
      ref,
      after.rows(post.name)(ref),
      Version(2)
    )
    PublishedCommit(
      before.position,
      after.position,
      Commit.between(List(changed), before.state, after.state)
    )

  test("a queued commit does not reopen a row that a later queued commit closed"):
    val closedFirst = state(1, isOpen = false)
    val opened = state(2, isOpen = true)
    val closedAgain = state(3, isOpen = false)
    val snapshot = SessionView.at(closedAgain, None, OpenPosts, defs)

    val (between, opening) =
      snapshot.advance(publication(closedFirst, opened), None, OpenPosts, defs)
    assertEquals(opening.gained, Set(RowKey(post.name, ref)))
    assertEquals(opening.patch.upserts, opened.rows)
    assertEquals(between.published, closedAgain)
    assert(!between.rows.containsId(ref))

    val (caughtUp, closing) =
      between.advance(publication(opened, closedAgain), None, OpenPosts, defs)
    assertEquals(closing.lost, Set(RowKey(post.name, ref)))
    assertEquals(closing.patch.deletes, Map(post.name -> Set(ref)))
    assertEquals(caughtUp.published, closedAgain)

    val reopened = state(4, isOpen = true)
    val (live, reopening) =
      caughtUp.advance(publication(closedAgain, reopened), None, OpenPosts, defs)
    assertEquals(reopening.gained, Set(RowKey(post.name, ref)))
    assertEquals(live.published, reopened)
    assert(live.rows.containsId(ref))
