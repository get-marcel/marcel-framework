package marcel.test

import marcel.async.*
import marcel.auth.{ExternalIdentity, UserCredential, UserCredentials}
import marcel.core.*
import marcel.entity.*
import marcel.jobs.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.db.*
import marcel.runtime.store.EventStore
import marcel.values.Email

import cats.effect.IO
import io.circe.Json
import io.circe.syntax.*
import munit.CatsEffectSuite

import java.nio.file.Files
import java.time.Instant

class RowLookupSpec extends CatsEffectSuite:
  private val job = MarcelEntity.of[TrackedJob]
  private val user = MarcelEntity.of[User]
  private val credential = MarcelEntity.of[UserCredential]

  private val tables =
    EntityTables.of(List(job, user, credential), Nil, Nil, Right(BuildFingerprint("test")))

  private def jobRow(id: String, jobType: String, status: JobStatus, context: List[Ref]) =
    Ref(id) -> TrackedJobCodec.encodeAsMap(
      TrackedJob(
        id = RefTo(id),
        createdAt = Instant.EPOCH,
        updatedAt = Instant.EPOCH,
        jobType = jobType,
        payload = Json.obj(),
        context = context,
        runAt = Instant.EPOCH,
        groupKey = s"group-$jobType",
        priority = 0,
        status = status,
        attempts = Nil,
        principalKind = JobPrincipalKind.System,
        principalActorId = None,
        principalSystemScope = AsyncWriteScope.none
      )
    )

  private val timerType = BuiltInJobTypes.TemporalRuleExecution
  private val done = JobStatus.Succeeded(Instant.EPOCH)
  private val rowA = Ref("a")

  private val jobs = Map(
    jobRow("j1", "report", JobStatus.Queued, List(rowA, Ref("b"))),
    jobRow("j2", "report", done, Nil),
    jobRow("j3", timerType, done, List(rowA)),
    jobRow("j4", timerType, JobStatus.Retrying(Instant.EPOCH), List(Ref("b")))
  )

  private val broken = Ref("j0") -> Map("jobType" -> 1.asJson)

  private val jobKeys = List(
    TrackedJobKey.OfType("report"),
    TrackedJobKey.OfType(timerType),
    TrackedJobKey.OfType("other"),
    TrackedJobKey.Pending,
    TrackedJobKey.InGroup("group-report"),
    TrackedJobKey.About(rowA),
    TrackedJobKey.TimerOf(rowA)
  )

  private def refsFound(rows: Map[Ref, EntityInstance]): List[List[String]] =
    jobKeys.map(EntityRows.foundBy(rows, TrackedJobKey.lookup, _).map(_._1.value))

  private def withRows(rows: RawDb)(check: RawDb => Unit): IO[Unit] =
    EventStore.open(Files.createTempFile("row-lookup-", ".db")).use { store =>
      fillTables(store.entityTables(tables), CommittedState(rows, EventId("0"), None)) *>
        IO.blocking(check(StoredEntities(tables, store.tableReads).open()))
    }

  test("each job key finds the same rows in memory and in the table"):
    val expected = List(
      List("j1", "j2"),
      List("j3", "j4"),
      Nil,
      List("j1", "j4"),
      List("j1", "j2"),
      List("j1", "j3"),
      List("j3")
    )
    assertEquals(refsFound(jobs), expected)
    withRows(Map(job.name -> jobs))(stored => assertEquals(refsFound(stored(job.name)), expected))

  test("a change that the table does not hold yet moves a row to its new keys"):
    withRows(Map(job.name -> jobs)) { stored =>
      val changed = stored(job.name)
        .updated(Ref("j1"), jobRow("j1", "other", done, Nil)._2)
        .removed(Ref("j3"))
      assertEquals(refsFound(changed), refsFound(changed.iterator.toMap))
      assertEquals(refsFound(changed).take(3), List(List("j2"), List("j4"), List("j1")))
    }

  test("absent refs are those without a row, whether the table holds the change or not"):
    withRows(Map(job.name -> jobs)) { stored =>
      val changed = stored(job.name)
        .updated(Ref("j9"), jobRow("j9", "other", done, Nil)._2)
        .removed(Ref("j3"))
      val refs = Set("j1", "j3", "j9", "none").map(Ref(_))
      val expected = Set("j3", "none").map(Ref(_))
      assertEquals(EntityRows.absent(changed, refs), expected)
      assertEquals(EntityRows.absent(changed.iterator.toMap, refs), expected)
    }

  test("a row that does not decode is found by every key"):
    withRows(Map(job.name -> (jobs + broken)))(stored =>
      refsFound(stored(job.name)).foreach(found => assertEquals(found.headOption, Some("j0")))
    )

  test("a saved change replaces the keys of its rows"):
    EventStore.open(Files.createTempFile("row-lookup-", ".db")).use { store =>
      val repo = store.entityTables(tables)
      val changed = jobs.updated(Ref("j1"), jobRow("j1", "other", done, Nil)._2).removed(Ref("j3"))
      val before = CommittedState(Map(job.name -> jobs), EventId("0"), None)
      val after = CommittedState(Map(job.name -> changed), EventId("1"), None)
      for
        _ <- fillTables(repo, before)
        _ <- repo.save(before.cursor, after, Set("j1", "j3").map(id => RowKey(job.name, Ref(id))))
        compared <- repo.compare(after)
        stored <- IO.blocking(StoredEntities(tables, store.tableReads).open())
        _ = assertEquals(compared, EntityTableRepo.Comparison.Equal)
        found <- IO.blocking(refsFound(stored(job.name)))
      yield assertEquals(found, refsFound(changed))
    }

  test("users are found by the scopes they hold"):
    def userRow(id: String, scopes: String*) =
      Ref(id) -> encodeAsMap(
        User(
          RefTo(id),
          Instant.EPOCH,
          Instant.EPOCH,
          Email.unsafe(s"$id@example.com"),
          isActive = id != "u3",
          PermissionScopes(scopes.map(PermissionScope(_)).toSet)
        )
      )(using user.encoder)
    val rows = Map(userRow("u1"), userRow("u2", "app:a", "app:b"), userRow("u3", "app:c"))
    withRows(Map(user.name -> rows)) { stored =>
      given TypedDb[Any] = TypedDb.detached(stored)
      def exists(scopes: String*) =
        Users.existsHoldingAll(PermissionScopes(scopes.map(PermissionScope(_)).toSet))
      assertEquals(
        TypedDb
          .detached[Any](stored)
          .view[User]
          .foundBy(UserKey.lookup, UserKey.HoldingAnyScope)
          .map(_.id.value),
        List("u2", "u3")
      )
      assertEquals(
        List(exists("app:a", "app:b"), exists("app:a", "app:c"), exists("app:c"), exists()),
        List(true, false, false, true)
      )
    }

  test("a credential is found by each of its external identities"):
    val identities = List(ExternalIdentity("google", "1"), ExternalIdentity("github", "1"))
    val row = encodeAsMap(
      UserCredential(RefTo("c1"), Instant.EPOCH, Instant.EPOCH, RefTo("u1"), None, identities)
    )(using credential.encoder)
    withRows(Map(credential.name -> Map(Ref("c1") -> row))) { stored =>
      given TypedDb[Any] = TypedDb.detached(stored)
      def owner(provider: String, subject: String) =
        UserCredentials.findByExternalIdentity(provider, subject).map(_.id.value)
      assertEquals(
        List(owner("google", "1"), owner("github", "1"), owner("google", "2")),
        List(Some("c1"), Some("c1"), None)
      )
    }
