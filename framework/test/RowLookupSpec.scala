package marcel.test

import marcel.appaccess.*
import marcel.async.*
import marcel.auth.{ExternalIdentity, UserCredential, UserCredentials}
import marcel.core.*
import marcel.effects.*
import marcel.entity.*
import marcel.jobs.*
import marcel.policy.*
import marcel.read.*
import marcel.rules.InvariantSet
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
  import EffectDeliveryMode.{AtMostOnce, ProviderIdempotent}

  private val job = MarcelEntity.of[TrackedJob]
  private val effect = MarcelEntity.of[TrackedEffect]
  private val user = MarcelEntity.of[User]
  private val credential = MarcelEntity.of[UserCredential]
  private val membership = MarcelEntity.of[AppMembership]

  private val tables =
    EntityTables.of(
      List(job, effect, user, credential, membership),
      Nil,
      InvariantSet.empty,
      Right(TestBuild("test"))
    )

  private def jobRow(
      id: String,
      jobType: String,
      status: JobStatus,
      context: List[Ref],
      payload: Json = Json.obj()
  ) =
    Ref(id) -> TrackedJobCodec.encodeAsMap(
      TrackedJob(
        id = RefTo(id),
        createdAt = Instant.EPOCH,
        updatedAt = Instant.EPOCH,
        jobType = jobType,
        payload = payload,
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
    TrackedJobKey.TimerOf(rowA),
    TrackedJobKey.PendingAnd(TrackedJobKey.OfType("report")),
    TrackedJobKey.PendingAnd(TrackedJobKey.InGroup("group-report")),
    TrackedJobKey.PendingAnd(TrackedJobKey.About(rowA)),
    TrackedJobKey.PendingAnd(TrackedJobKey.About(Ref("b")))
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
      List("j3"),
      List("j1"),
      List("j1"),
      List("j1"),
      List("j1", "j4")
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

  test("a job that ends is found by none of its pending keys, and by its others as before"):
    val ended = jobs.updated(Ref("j1"), jobRow("j1", "report", done, List(rowA, Ref("b")))._2)
    val expected = List(
      List("j1", "j2"),
      List("j3", "j4"),
      Nil,
      List("j4"),
      List("j1", "j2"),
      List("j1", "j3"),
      List("j3"),
      Nil,
      Nil,
      Nil,
      List("j4")
    )
    EventStore.open(Files.createTempFile("row-lookup-", ".db")).use { store =>
      val repo = store.entityTables(tables)
      val before = CommittedState(Map(job.name -> jobs), EventId("0"), None)
      val after = CommittedState(Map(job.name -> ended), EventId("1"), None)
      def stored = StoredEntities(tables, store.tableReads).open()(job.name)
      for
        _ <- fillTables(repo, before)
        unsaved <- IO.blocking(refsFound(stored.updated(Ref("j1"), ended(Ref("j1")))))
        _ <- repo.save(before.cursor, after, Set(RowKey(job.name, Ref("j1"))))
        saved <- IO.blocking(refsFound(stored))
      yield
        assertEquals(refsFound(ended), expected)
        assertEquals(unsaved, expected)
        assertEquals(saved, expected)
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

  test("a lookup without a table of its keys fails by name, and only on rows from a table"):
    val unregistered = RowLookup[TrackedJob, String](job => Set(job.jobType))(List(_))
    def found(rows: Map[Ref, EntityInstance]) =
      EntityRows.foundBy(rows, unregistered, "report").map(_._1.value)
    withRows(Map(job.name -> jobs)) { stored =>
      assertEquals(found(stored(job.name).iterator.toMap), List("j1", "j2"))
      val failure = intercept[IllegalArgumentException](found(stored(job.name)))
      assertEquals(failure.getMessage, "no table holds the keys of this trackedJob lookup")
    }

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

  test("the active carriers of an effect are its unfinished jobs"):
    def carrier(id: String, carried: EffectJob, status: JobStatus) =
      jobRow(id, carried.jobType, status, Nil, carried.payload)
    val carriers = Map(
      carrier("c1", EffectJob.Execution(RefTo("e1")), JobStatus.Queued),
      carrier("c2", EffectJob.Execution(RefTo("e1")), done),
      carrier("c3", EffectJob.Reconciliation(RefTo("e1")), JobStatus.Retrying(Instant.EPOCH)),
      carrier("c4", EffectJob.Execution(RefTo("e2")), JobStatus.Queued)
    )
    def found(db: RawDb) = Carrier.activeCarriers(db, RefTo("e1")).map(_.id.value).toSet
    val rows: RawDb = Map(job.name -> (jobs ++ carriers + broken))
    assertEquals(found(rows), Set("c1", "c3"))
    withRows(rows)(stored => assertEquals(found(stored), Set("c1", "c3")))

  private def effectOf(
      id: String,
      effectType: String,
      deliveryMode: EffectDeliveryMode,
      status: EffectStatus = EffectStatus.Queued,
      context: List[Ref] = Nil
  ): TrackedEffect =
    TrackedEffect(
      id = RefTo(id),
      createdAt = Instant.EPOCH,
      updatedAt = Instant.EPOCH,
      effectType = effectType,
      deliveryMode = deliveryMode,
      providerIdempotencyKey = Option.when(deliveryMode == ProviderIdempotent)(id),
      payload = Json.obj(),
      context = context,
      status = status,
      execution = ExecutionLink.Idle,
      attempts = Nil,
      localCompletionFailure = None,
      reconciledThroughAttempt = None,
      principalKind = JobPrincipalKind.System,
      principalActorId = None,
      principalSystemScope = AsyncWriteScope.none
    )

  private def attempt(number: Int) =
    EffectAttempt(
      number,
      CarrierAttempt(RefTo("c1"), number),
      Instant.EPOCH,
      Some(AttemptOutcome.Succeeded(Instant.EPOCH))
    )

  test("each effect key finds the same rows in memory and in the table"):
    val sent = EffectStatus.Sent(Instant.EPOCH)
    val (mail, charge) = ("mail", "charge")
    val queued = ExecutionLink.Queued(RefTo("c1"))
    val effects = List(
      effectOf("e1", mail, ProviderIdempotent, context = List(rowA)).copy(execution = queued),
      effectOf("e2", mail, AtMostOnce, sent, List(rowA, Ref("b"))),
      effectOf("e3", charge, AtMostOnce, sent).copy(providerIdempotencyKey = Some("e3")),
      effectOf("e4", charge, ProviderIdempotent, sent).copy(execution = queued),
      effectOf("e5", mail, ProviderIdempotent, EffectStatus.Retrying(Instant.EPOCH))
    ).map(row => row.id.toRef -> TrackedEffectCodec.encodeAsMap(row)).toMap
    val expected = List[(TrackedEffectKey, List[String])](
      TrackedEffectKey.OfType(mail, ProviderIdempotent) -> List("e1", "e5"),
      TrackedEffectKey.OfType(mail, AtMostOnce) -> List("e2"),
      TrackedEffectKey.OfType(charge, ProviderIdempotent) -> List("e4"),
      TrackedEffectKey.OfType(charge, AtMostOnce) -> List("e3"),
      TrackedEffectKey.Pending -> List("e1", "e5"),
      TrackedEffectKey.About(mail, rowA) -> List("e1", "e2"),
      TrackedEffectKey.About(mail, Ref("b")) -> List("e2"),
      TrackedEffectKey.About(charge, rowA) -> Nil,
      TrackedEffectKey.Flawed -> List("e3", "e4"),
      TrackedEffectKey.PendingAnd(TrackedEffectKey.OfType(mail, ProviderIdempotent)) ->
        List("e1", "e5"),
      TrackedEffectKey.PendingAnd(TrackedEffectKey.OfType(mail, AtMostOnce)) -> Nil,
      TrackedEffectKey.PendingAnd(TrackedEffectKey.About(mail, rowA)) -> List("e1")
    )
    def found(rows: Map[Ref, EntityInstance]) =
      expected.map((key, _) =>
        key -> TrackedEffectKey
          .effectsIn(rows, key)
          .map((ref, decoded) => (ref.value, decoded.isRight))
      )
    def withDecoded(broken: List[String]) =
      expected.map((key, refs) => key -> (broken.map(_ -> false) ++ refs.map(_ -> true)))
    val withBroken = effects + (Ref("e0") -> Map("effectType" -> 1.asJson))
    assertEquals(found(effects), withDecoded(Nil))
    assertEquals(found(withBroken), withDecoded(List("e0")))
    withRows(Map(effect.name -> effects))(stored =>
      assertEquals(found(stored(effect.name)), withDecoded(Nil))
    ) *> withRows(Map(effect.name -> withBroken))(stored =>
      assertEquals(found(stored(effect.name)), withDecoded(List("e0")))
    )

  test("the errors of an effect record name its provider key and its attempt numbers"):
    val idempotent = effectOf("e1", "mail", ProviderIdempotent)
    val atMostOnce = effectOf("e2", "mail", AtMostOnce)
    val keyMissing = "ProviderIdempotent requires providerIdempotencyKey='e1'"
    assertEquals(idempotent.copy(attempts = List(attempt(1), attempt(2))).recordErrors, Nil)
    assertEquals(atMostOnce.recordErrors, Nil)
    assertEquals(idempotent.copy(providerIdempotencyKey = None).recordErrors, List(keyMissing))
    assertEquals(
      idempotent.copy(providerIdempotencyKey = Some("e9")).recordErrors,
      List(keyMissing)
    )
    assertEquals(
      atMostOnce
        .copy(providerIdempotencyKey = Some("e2"), attempts = List(attempt(1), attempt(3)))
        .recordErrors,
      List(
        "AtMostOnce must not carry a provider idempotency key",
        "effect attempts must be contiguous; position 2 carries 3"
      )
    )

  private def userRow(id: String, scopes: String*) =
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

  test("the people who await approval are found among all memberships"):
    val invited =
      MembershipStatus.Invited(AdmissionRoles.none, LinkCounter.first, Instant.EPOCH)
    val awaiting = MembershipStatus.AwaitingApproval(Instant.EPOCH)
    def membershipRow(id: String, status: MembershipStatus, userId: Option[String]) =
      Ref(id) -> encodeAsMap(
        AppMembership(
          RefTo(id),
          Instant.EPOCH,
          Instant.EPOCH,
          Option.when(userId.isEmpty)(Email.unsafe(s"$id@example.com")),
          status,
          userId.map(RefTo[User](_))
        )
      )(using membership.encoder)
    val memberships = Map(
      membershipRow("m1", awaiting, Some("u2")),
      membershipRow("m2", MembershipStatus.Active, Some("u3")),
      membershipRow("m3", invited, None),
      membershipRow("m4", awaiting, Some("u1"))
    )
    val rows = Map(
      user.name -> Map(userRow("u1"), userRow("u2"), userRow("u3")),
      membership.name -> memberships
    )
    def awaitingIn(db: RawDb) =
      AppPeople.awaitingApproval(using TypedDb.detached[Any](db)).map(_.email.value)
    val expected = List("u1@example.com", "u2@example.com")
    assertEquals(awaitingIn(rows), expected)
    withRows(rows)(stored => assertEquals(awaitingIn(stored), expected))

  test("users are found by the scopes they hold"):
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
