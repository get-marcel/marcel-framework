package marcel.test

import java.time.{Instant, LocalDate}

import cats.effect.{IO, Ref, Resource}
import cats.syntax.all.*
import com.comcast.ip4s.{host, port}
import io.circe.parser.parse
import io.circe.syntax.*
import io.circe.{Codec, Json}
import marcel.boot.*
import marcel.contracts.*
import marcel.core.*
import marcel.entity.*
import marcel.evolution.*
import marcel.forms.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.runtime.publication.IndexRequirement
import marcel.runtime.store.*
import marcel.schema.*
import marcel.server.*
import marcel.appaccess.DeclaredAccess
import marcel.auth.{AuthConfig, AuthMiddleware, JwtCodec}
import marcel.effects.{Clock, CommandPortRegistry, Random, ReadEffect}
import marcel.transport.CommandRequest
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.{circeEntityDecoder, circeEntityEncoder}
import org.http4s.implicits.*
import org.http4s.server.websocket.WebSocketBuilder2
import org.typelevel.ci.CIString

import java.net.URI as JUri
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.nio.file.{Files as JFiles, Path}
import scala.concurrent.duration.*

class PromotionSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 30.seconds

  private val uuid = "22222222-2222-2222-2222-222222222222"
  private val authSecret: Array[Byte] = Array.fill[Byte](32)(7)

  private val memberDef = EntityDef[Json](
    name = EntityName("member"),
    fields = Map("name" -> FieldDef.Str(required = true))
  )

  private def member(name: String): EventDraft =
    EventDraft.EntityCreated(EntityName("member"), Map("name" -> Json.fromString(name)))

  private object AddMemberMigration extends Migration[Any]:
    override val slug: String = "add_migrated_member"
    def date: LocalDate = LocalDate.of(2026, 11, 18)
    override def run(using
        db: TypedDb[Any],
        clock: Clock,
        random: Random,
        cap: ReadEffect
    ): List[EventDraft] = List(member("migrated"))

  final case class AddMemberArgs(name: String) derives Codec.AsObject

  private object AddMemberSpec extends CommandSpec[Any, Unit, AddMemberArgs, Unit]:
    override val name: CommandName = CommandName("add_member")
    def access: AccessRule[Any, Unit, AddMemberArgs, Unit] = AccessRule.public[Any, AddMemberArgs]
    def validate(args: AddMemberArgs, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: AddMemberArgs, db: TypedDb[Any]): List[EventDraft] = Nil

  private object AddMemberHandler
      extends CommandHandler[Any, Unit, Any, AddMemberArgs, Unit](AddMemberSpec):
    def handle(args: AddMemberArgs, proof: Unit, ports: Any)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] = Right(List(member(args.name)))

  private val freshPath: IO[Path] = IO(JFiles.createTempFile("promotion-spec-", ".db"))

  private def opts(
      dbPath: Path,
      s3log: Option[S3EventLog],
      migrations: List[Migration[?]] = Nil,
      leaseConfig: Option[S3EventLogConfig] = None
  ): RuntimeOptions[Unit, Unit, Unit] =
    RuntimeOptions[Unit, Unit, Unit](
      appPublicUrl = AppPublicUrl.forScenarios,
      commandPorts = CommandPortRegistry(()),
      readPolicy = ReadPolicy.denyAll,
      authContextEncoder = io.circe.Encoder.encodeUnit,
      dbPath = dbPath,
      entities = List(memberDef),
      ports = (),
      handlers = List(AddMemberHandler),
      migrations = migrations,
      appId = Some(uuid),
      s3EventLog = s3log,
      s3LeaseConfig = leaseConfig
    )

  private def writerWithMember(
      s3log: S3EventLog,
      leaseConfig: Option[S3EventLogConfig] = None
  ): IO[Unit] =
    freshPath.flatMap(path =>
      Runtime
        .create(opts(path, Some(s3log), leaseConfig = leaseConfig))
        .use(_.append(member("A")).void)
    )

  private def candidate(
      s3log: S3EventLog,
      leaseConfig: Option[S3EventLogConfig] = None
  ): Resource[IO, Runtime[IO, Unit, Unit, Unit]] =
    Resource
      .eval(freshPath)
      .flatMap(path =>
        Runtime.create(
          opts(path, Some(s3log), List(AddMemberMigration), leaseConfig),
          Promotion.OnRequest
        )
      )

  private def headLastSeq(s3: InMemoryS3Ops): IO[Long] =
    s3.stored(s"$uuid/HEAD").map { stored =>
      val (bytes, _) = stored.getOrElse(fail("HEAD is missing"))
      HeadBody.parse(bytes).toTry.get.lastSeq
    }

  private val storingSegments = S3EventLogConfig(headCapacity = NoHeadCapacity)

  private def segmentKeys(s3: InMemoryS3Ops): IO[List[String]] =
    s3.list("").map(_.filter(_.contains("/seg-")))

  private def memberNames(events: List[Event]): List[String] =
    events.collect {
      case created: Event.EntityCreated if created.entity == memberDef.name =>
        created.data("name").asString.getOrElse("")
    }

  test("a supervised boot ships nothing and refuses writes until promoted"):
    for
      (s3log, s3) <- InMemoryS3Ops.fresh
      _ <- writerWithMember(s3log)
      _ <- candidate(s3log).use { rt =>
        for
          headAtBoot <- headLastSeq(s3)
          statusAtBoot <- rt.promotionStatus
          write <- rt.append(member("B")).attempt
          resumed <- rt.unquiesce
        yield
          assertEquals(headAtBoot, 1L)
          assertEquals(statusAtBoot, PromotionStatus.AwaitingPromotion)
          assertEquals(write, Left(Runtime.AwaitingPromotionException))
          assertEquals(resumed, false)
      }
      tail <- s3log.readContiguousTail(uuid)
    yield assertEquals(memberNames(tail), List("A"))

  test("promote ships the boot delta once, then admits writes"):
    for
      (s3log, s3) <- InMemoryS3Ops.fresh
      _ <- writerWithMember(s3log)
      _ <- candidate(s3log).use { rt =>
        for
          first <- rt.promote
          headAfterFirst <- s3.stored(s"$uuid/HEAD").map(_.map((_, etag) => etag))
          second <- rt.promote
          headAfterSecond <- s3.stored(s"$uuid/HEAD").map(_.map((_, etag) => etag))
          _ <- rt.append(member("B"))
          tail <- s3log.readContiguousTail(uuid)
          status <- rt.promotionStatus
        yield
          assertEquals(first, Right(()))
          assertEquals(second, Right(()))
          assertEquals(headAfterSecond, headAfterFirst)
          assertEquals(status, PromotionStatus.Promoted)
          assertEquals(memberNames(tail), List("A", "migrated", "B"))
      }
    yield ()

  private enum Fault:
    case Healthy, SegmentPutsFail, HeadPutLandsThenFails, HeadPutUnanswered, HeadUnreachable,
      HeadPutLandsUnseen, HaltAfterSegmentPut, Halted

  private def faulty(inner: S3Ops, fault: Ref[IO, Fault]): S3EventLog =
    import FaultyS3Ops.{Fault as Answer, down}
    FaultyS3Ops.over(inner) { call =>
      fault.get.flatMap {
        case Fault.SegmentPutsFail if call.isSegment => IO.pure(Answer.Fail(down))
        case Fault.HeadPutLandsThenFails if call == FaultyS3Ops.Call.Put(s"$uuid/HEAD") =>
          fault.set(Fault.Healthy).as(Answer.ApplyThenFail(down))
        case Fault.HeadPutUnanswered if call == FaultyS3Ops.Call.Put(s"$uuid/HEAD") =>
          IO.pure(Answer.Fail(down))
        case Fault.HeadUnreachable if call.isHead => IO.pure(Answer.Fail(down))
        case Fault.HeadPutLandsUnseen if call == FaultyS3Ops.Call.Put(s"$uuid/HEAD") =>
          IO.pure(Answer.ApplyThenFail(down))
        case Fault.HeadPutLandsUnseen if call.isHead => IO.pure(Answer.Fail(down))
        case Fault.HaltAfterSegmentPut if call.isSegment =>
          fault.set(Fault.Halted).as(Answer.Pass)
        case Fault.Halted => IO.pure(Answer.Fail(down))
        case _ => IO.pure(Answer.Pass)
      }
    }

  private val quickShipRetry =
    Some(S3EventLogConfig(shipRetry = ShipRetryPolicy(200.millis, 20.millis, 50.millis, 50.millis)))
  private val quickSegmentShipRetry =
    quickShipRetry.map(_.copy(headCapacity = NoHeadCapacity))

  test("a failed segment write leaves HEAD alone, and promoting again writes the delta once"):
    for
      (s3log, s3) <- InMemoryS3Ops.fresh
      _ <- writerWithMember(s3log, Some(storingSegments))
      fault <- Ref.of[IO, Fault](Fault.Healthy)
      _ <- candidate(faulty(s3, fault), quickSegmentShipRetry).use { rt =>
        for
          _ <- fault.set(Fault.SegmentPutsFail)
          failed <- rt.promote
          headAfterFailure <- headLastSeq(s3)
          refused <- rt.append(member("B")).attempt
          _ <- fault.set(Fault.Healthy)
          retried <- rt.promote
          segmentsAfterRetry <- segmentKeys(s3)
          tail <- s3log.readContiguousTail(uuid)
        yield
          assertEquals(
            failed.left.map(_.toString),
            Left(
              "the boot state was not written to the canonical log: " +
                s"[ship] $uuid seq 2..3 did not commit: S3 still failed when the 200 milliseconds retry budget ran out: " +
                "S3 call inconclusive: S3 is down"
            )
          )
          assertEquals(headAfterFailure, 1L)
          assertEquals(refused, Left(Runtime.AwaitingPromotionException))
          assertEquals(retried, Right(()))
          assertEquals(segmentsAfterRetry.size, 2)
          assertEquals(memberNames(tail), List("A", "migrated"))
      }
    yield ()

  test("a HEAD write that lands but answers with an error still promotes"):
    for
      (s3log, s3) <- InMemoryS3Ops.fresh
      _ <- writerWithMember(s3log)
      fault <- Ref.of[IO, Fault](Fault.Healthy)
      promoted <- candidate(faulty(s3, fault), quickShipRetry).use(rt =>
        fault.set(Fault.HeadPutLandsThenFails) *> rt.promote
      )
      head <- headLastSeq(s3)
      tail <- s3log.readContiguousTail(uuid)
    yield
      assertEquals(promoted, Right(()))
      assertEquals(head, 3L)
      assertEquals(memberNames(tail), List("A", "migrated"))

  test("an unreadable HEAD leaves the outcome unknown, and promoting again settles it"):
    for
      (s3log, s3) <- InMemoryS3Ops.fresh
      _ <- writerWithMember(s3log)
      fault <- Ref.of[IO, Fault](Fault.Healthy)
      _ <- candidate(faulty(s3, fault), quickShipRetry).use { rt =>
        for
          _ <- fault.set(Fault.HeadUnreachable)
          unknown <- rt.promote
          _ <- fault.set(Fault.Healthy)
          settled <- rt.promote
          head <- headLastSeq(s3)
        yield
          assertEquals(
            unknown.left.map(_.toString),
            Left(
              "the boot state may or may not be in the canonical log: " +
                s"[ship] $uuid seq 2..3 may have committed: S3 still failed when the 200 milliseconds retry budget ran out: " +
                "S3 call inconclusive: S3 is down"
            )
          )
          assertEquals(settled, Right(()))
          assertEquals(head, 3L)
      }
    yield ()

  test("a HEAD write that gets no answer leaves the outcome unknown while HEAD reads answer"):
    for
      (s3log, s3) <- InMemoryS3Ops.fresh
      _ <- writerWithMember(s3log)
      fault <- Ref.of[IO, Fault](Fault.Healthy)
      _ <- candidate(faulty(s3, fault), quickShipRetry).use { rt =>
        for
          _ <- fault.set(Fault.HeadPutUnanswered)
          unknown <- rt.promote
          _ <- fault.set(Fault.Healthy)
          settled <- rt.promote
          head <- headLastSeq(s3)
        yield
          assertEquals(
            unknown.left.map(_.toString),
            Left(
              "the boot state may or may not be in the canonical log: " +
                s"[ship] $uuid seq 2..3 may have committed: S3 still failed when the 200 milliseconds retry budget ran out: " +
                "S3 call inconclusive: S3 is down"
            )
          )
          assertEquals(settled, Right(()))
          assertEquals(head, 3L)
      }
    yield ()

  test("promoting again after a HEAD write that landed unseen stays unknown until HEAD answers"):
    for
      (s3log, s3) <- InMemoryS3Ops.fresh
      _ <- writerWithMember(s3log)
      fault <- Ref.of[IO, Fault](Fault.Healthy)
      _ <- candidate(faulty(s3, fault), quickShipRetry).use { rt =>
        for
          _ <- fault.set(Fault.HeadPutLandsUnseen)
          first <- rt.promote
          second <- rt.promote
          _ <- fault.set(Fault.Healthy)
          settled <- rt.promote
          head <- headLastSeq(s3)
        yield
          val unknown = Left(
            "the boot state may or may not be in the canonical log: " +
              s"[ship] $uuid seq 2..3 may have committed: S3 still failed when the 200 milliseconds retry budget ran out: " +
              "S3 call inconclusive: S3 is down"
          )
          assertEquals(
            (first.left.map(_.toString), second.left.map(_.toString)),
            (unknown, unknown)
          )
          assertEquals((settled, head), (Right(()), 3L))
      }
    yield ()

  test("promoting again after a HEAD write that landed unseen settles from HEAD as PUTs fail"):
    for
      (s3log, s3) <- InMemoryS3Ops.fresh
      _ <- writerWithMember(s3log, Some(storingSegments))
      fault <- Ref.of[IO, Fault](Fault.Healthy)
      _ <- candidate(faulty(s3, fault), quickSegmentShipRetry).use { rt =>
        for
          _ <- fault.set(Fault.HeadPutLandsUnseen)
          first <- rt.promote
          _ <- fault.set(Fault.SegmentPutsFail)
          second <- rt.promote
          headAfterPromotion <- headLastSeq(s3)
          _ <- fault.set(Fault.Healthy)
          _ <- rt.append(member("B"))
          headAfterWrite <- headLastSeq(s3)
        yield
          first match
            case Left(PromotionFailure.OutcomeUnknown(_)) => ()
            case other => fail(s"the first promotion ended $other")
          assertEquals((second, headAfterPromotion, headAfterWrite), (Right(()), 3L, 4L))
      }
    yield ()

  test("a candidate quiesced before promotion never becomes the writer"):
    for
      (s3log, s3) <- InMemoryS3Ops.fresh
      _ <- writerWithMember(s3log)
      _ <- candidate(s3log).use { rt =>
        for
          _ <- rt.quiesce
          promoted <- rt.promote
          resumed <- rt.unquiesce
          write <- rt.append(member("B")).attempt
          status <- rt.promotionStatus
          head <- headLastSeq(s3)
        yield
          assertEquals(promoted, Left(PromotionFailure.QuiescedBeforePromotion))
          assertEquals(resumed, false)
          assertEquals(write, Left(Runtime.QuiescedException))
          assertEquals(status, PromotionStatus.QuiescedBeforePromotion)
          assertEquals(head, 1L)
      }
    yield ()

  test("writer services such as segment compaction start only after promotion"):
    for
      (s3log, s3) <- InMemoryS3Ops.fresh
      _ <- freshPath.flatMap(path =>
        Runtime
          .create(opts(path, Some(s3log), leaseConfig = Some(storingSegments)))
          .use(rt => (1 to 24).toList.traverse_(n => rt.append(member(s"member-$n"))))
      )
      shipped <- segmentKeys(s3)
      _ <- candidate(s3log).use { rt =>
        for
          _ <- IO.sleep(300.millis)
          beforePromote <- segmentKeys(s3)
          _ <- rt.promote
          _ <- segmentKeys(s3).iterateUntil(_.size < shipped.size).timeout(5.seconds)
        yield assertEquals(beforePromote, shipped, "an unpromoted runtime compacted the log")
      }
    yield ()

  test("a running app merges its segments again after enough new events"):
    val schedule = CompactionSchedule(everyEvents = 20, checkEvery = 20.millis)
    val names = (1 to 48).toList.map(n => s"member-$n")
    for
      (s3log, s3) <- InMemoryS3Ops.fresh
      path <- freshPath
      _ <- Runtime
        .create(
          opts(path, Some(s3log), leaseConfig = Some(storingSegments.copy(compaction = schedule)))
        )
        .use { rt =>
          names
            .grouped(24)
            .toList
            .traverse_(batch =>
              batch.traverse_(name => rt.append(member(name))) *>
                segmentKeys(s3).iterateUntil(_.size < 24).timeout(5.seconds)
            )
        }
      events <- s3log.readContiguousTail(uuid)
    yield assertEquals(memberNames(events), names)

  test("a merge that failed is tried again without new events, but only by the writer"):
    val schedule = CompactionSchedule(checkEvery = 20.millis)
    for
      (s3log, s3) <- InMemoryS3Ops.fresh
      _ <- freshPath.flatMap(path =>
        Runtime
          .create(opts(path, Some(s3log), leaseConfig = Some(storingSegments)))
          .use(rt => (1 to 24).toList.traverse_(n => rt.append(member(s"member-$n"))))
      )
      shipped <- segmentKeys(s3)
      areMergesFailing <- Ref.of[IO, Boolean](true)
      failingLog = FaultyS3Ops.over(s3) {
        case call: FaultyS3Ops.Call.Put if call.isSegment =>
          areMergesFailing.get.ifF(
            FaultyS3Ops.Fault.Fail(FaultyS3Ops.down),
            FaultyS3Ops.Fault.Pass
          )
        case _ => IO.pure(FaultyS3Ops.Fault.Pass)
      }
      path <- freshPath
      _ <- Runtime
        .create(
          opts(
            path,
            Some(failingLog),
            leaseConfig = Some(storingSegments.copy(compaction = schedule))
          )
        )
        .use { rt =>
          for
            _ <- IO.sleep(200.millis)
            whileFailing <- segmentKeys(s3)
            _ <- rt.quiesce
            // A pass under way at the quiesce still ends in failure.
            _ <- IO.sleep(100.millis)
            _ <- areMergesFailing.set(false)
            _ <- IO.sleep(200.millis)
            whileQuiesced <- segmentKeys(s3)
            isResumed <- rt.unquiesce
            _ <- segmentKeys(s3).iterateUntil(_.size < shipped.size).timeout(5.seconds)
          yield
            assertEquals((whileFailing, whileQuiesced), (shipped, shipped))
            assertEquals(isResumed, true)
        }
    yield ()

  test("a boot deletes the snapshot.json an older release left beside the database"):
    for
      directory <- IO(JFiles.createTempDirectory("promotion-spec-snapshot-"))
      snapshot <- IO(JFiles.writeString(directory.resolve("snapshot.json"), "{}"))
      isLeft <- Runtime
        .create(opts(directory.resolve("app.db"), None), Promotion.OnRequest)
        .use(_ => IO(JFiles.exists(snapshot)))
    yield assertEquals(isLeft, false)

  test("each promotion failure answers only its wire code"):
    val cause = RuntimeException("s3://bucket/app/HEAD is down")
    assertEquals(
      List(
        PromotionFailure.QuiescedBeforePromotion,
        PromotionFailure.Quiesced,
        PromotionFailure.NotWritten(cause),
        PromotionFailure.OutcomeUnknown(cause),
        PromotionFailure.WriterFailed(cause)
      ).map(PromotionFailedResponse.of(_).asJson.noSpaces),
      List(
        """{"error":"QUIESCED_BEFORE_PROMOTION"}""",
        """{"error":"QUIESCED"}""",
        """{"error":"NOT_WRITTEN"}""",
        """{"error":"OUTCOME_UNKNOWN"}""",
        """{"error":"WRITER_FAILED"}"""
      )
    )

  test("a promoted runtime quiesced later answers that its boot state is canonical"):
    for
      (s3log, _) <- InMemoryS3Ops.fresh
      _ <- candidate(s3log).use { rt =>
        for
          _ <- rt.promote
          _ <- rt.quiesce
          promotedAgain <- rt.promote
          status <- rt.promotionStatus
        yield
          assertEquals(promotedAgain, Left(PromotionFailure.Quiesced))
          assertEquals(status, PromotionStatus.Quiesced)
      }
    yield ()

  test("a HEAD left past the chain by an older shipper never admits an uncovered segment"):
    for
      (s3log, s3) <- InMemoryS3Ops.fresh
      _ <- writerWithMember(s3log, Some(storingSegments))
      (_, headEtag) <- s3.stored(s"$uuid/HEAD").map(_.getOrElse(fail("HEAD is missing")))
      _ <- s3.put(
        s"$uuid/HEAD",
        """{"epoch":1,"lastSeq":5}""".getBytes("UTF-8"),
        Precondition.IfMatch(headEtag)
      )
      fault <- Ref.of[IO, Fault](Fault.Healthy)
      promoted <- candidate(faulty(s3, fault), quickSegmentShipRetry).use(rt =>
        fault.set(Fault.HaltAfterSegmentPut) *> rt.promote
      )
      segments <- segmentKeys(s3)
      head <- headLastSeq(s3)
      tail <- s3log.readContiguousTail(uuid)
    yield
      assertEquals(
        promoted.left.map(_.toString),
        Left(
          "the boot state may or may not be in the canonical log: " +
            s"[ship] $uuid seq 2..3 may have committed: S3 still failed when the 200 milliseconds retry budget ran out: " +
            "S3 call inconclusive: S3 is down"
        )
      )
      assertEquals(segments.size, 2)
      assertEquals(head, 1L)
      assertEquals(memberNames(tail), List("A"))

  test("a candidate that dies unpromoted leaves HEAD alone, so the old writer resumes"):
    for
      (s3log, s3) <- InMemoryS3Ops.fresh
      path <- freshPath
      leaseConfig = Some(S3EventLogConfig(ttlMs = 2000L, renewMs = 80L))
      _ <- Runtime
        .create(opts(path, Some(s3log), leaseConfig = leaseConfig))
        .use { old =>
          for
            _ <- old.append(member("A"))
            _ <- old.quiesce
            fault <- Ref.of[IO, Fault](Fault.Healthy)
            (_, releaseCandidate) <- candidate(
              faulty(s3, fault),
              leaseConfig
            ).allocated
            recovery = for
              _ <- fault.set(Fault.Halted)
              headAfterCandidate <- headLastSeq(s3)
              resumed <- old.unquiesce
              _ <- old.append(member("B"))
              tail <- s3log.readContiguousTail(uuid)
            yield
              assertEquals(headAfterCandidate, 1L)
              assert(resumed, "the old writer must resume after an unpromoted candidate")
              assertEquals(memberNames(tail), List("A", "B"))
            _ <- recovery.guarantee(releaseCandidate)
          yield ()
        }
    yield ()

  test("a candidate that lost its lease refuses promotion"):
    for
      (s3log, s3) <- InMemoryS3Ops.fresh
      _ <- writerWithMember(s3log)
      _ <- candidate(s3log, Some(S3EventLogConfig(ttlMs = 300L, renewMs = 80L))).use { rt =>
        for
          _ <- IO.sleep(500.millis)
          taken = LeaseBody(epoch = 9L, holder = "another", expEpochMs = Long.MaxValue)
          takeOver = s3.stored(s"$uuid/LEASE").flatMap { stored =>
            val (_, leaseEtag) = stored.getOrElse(fail("no lease"))
            s3.put(
              s"$uuid/LEASE",
              taken.asJson.noSpaces.getBytes("UTF-8"),
              Precondition.IfMatch(leaseEtag)
            )
          }
          // A renewal between the read and the PUT rotates the ETag.
          _ <- takeOver.iterateUntil(_.isRight)
          _ <- IO.sleep(500.millis)
          promoted <- rt.promote
          write <- rt.append(member("B")).attempt
        yield
          assertEquals(
            promoted.left.map(_.toString),
            Left(
              "the boot state was not written to the canonical log: the runtime lost its S3 lease"
            )
          )
          assertEquals(write, Left(Runtime.AwaitingPromotionException))
      }
    yield ()

  test("an unpromoted candidate keeps its lease alive"):
    for
      (s3log, _) <- InMemoryS3Ops.fresh
      _ <- candidate(s3log, Some(S3EventLogConfig(ttlMs = 300L, renewMs = 80L))).use { _ =>
        for
          _ <- IO.sleep(1.second)
          now <- IO.realTime.map(_.toMillis)
          contender <- s3log.acquireOrFail(uuid, "contender", now, 30000L)
        yield contender match
          case AcquireOutcome.Held(_) => ()
          case other => fail(s"the waiting candidate lost its lease: $other")
      }
    yield ()

  test("without S3, promotion makes the candidate's copy the canonical log"):
    for
      path <- freshPath
      _ <- Runtime.create(opts(path, None)).use(_.append(member("A")).void)
      _ <- Runtime
        .create(opts(path, None, List(AddMemberMigration)), Promotion.OnRequest)
        .use { rt =>
          for
            beforePromote <- EventStore.readAll(path)
            promoted <- rt.promote
            afterPromote <- EventStore.readAll(path)
            repeated <- rt.promote
            _ <- rt.append(member("B"))
            afterWrite <- EventStore.readAll(path)
          yield
            assertEquals(memberNames(beforePromote), List("A"))
            assertEquals(promoted, Right(()))
            assertEquals(repeated, Right(()))
            assertEquals(memberNames(afterPromote), List("A", "migrated"))
            assertEquals(memberNames(afterWrite), List("A", "migrated", "B"))
        }
      afterClose <- EventStore.readAll(path)
    yield assertEquals(memberNames(afterClose), List("A", "migrated", "B"))

  test("without S3, a discarded candidate leaves the canonical log untouched"):
    for
      path <- freshPath
      _ <- Runtime.create(opts(path, None)).use(_.append(member("A")).void)
      before <- EventStore.readAll(path)
      _ <- Runtime
        .create(opts(path, None, List(AddMemberMigration)), Promotion.OnRequest)
        .use(_ => IO.unit)
      after <- EventStore.readAll(path)
    yield assertEquals(after, before)

  private def serve(runtime: Runtime[IO, Unit, Unit, Unit]): IO[HttpApp[IO]] =
    for
      webDir <- IO(JFiles.createTempDirectory("promotion-spec-web-"))
      sockets <- WebSocketBuilder2[IO]
    yield AuthMiddleware(AuthConfig(authSecret), runtime.currentDb)(
      MarcelServer.routes(
        runtime,
        SchemaDoc(Nil, List(SchemaCommandDoc(AddMemberSpec.name.value)), Nil, Nil),
        ReadPolicy.denyAll,
        io.circe.Encoder.encodeUnit,
        Runtime.entityDefsByName(List(memberDef)),
        access = DeclaredAccess.inviteOnly,
        scopeRegistry = ScopeRegistry.empty,
        adminJobsEnabled = false,
        webDir = fs2.io.file.Path.fromNioPath(webDir),
        ws = sockets,
        servedIndex = TestServedIndex.of(webDir)
      )
    ).orNotFound

  private val supervisorBearer: Header.Raw =
    val token = JwtCodec.sign(
      authSecret,
      RefTo[User](AuthMiddleware.InternalAdminSubject),
      Instant.now(),
      1.hour
    )
    Header.Raw(CIString("Authorization"), s"Bearer $token")

  private def addMember(app: HttpApp[IO], name: String): IO[(Status, Json)] =
    val body = CommandRequest(
      args = Json.obj("name" -> name.asJson),
      clientReqId = ClientReqId.fresh().value
    )
    app
      .run(Request[IO](Method.POST, uri"/__marcel/commands/add_member").withEntity(body.asJson))
      .flatMap(response => response.as[Json].map(json => (response.status, json)))

  private def admin(app: HttpApp[IO], method: Method, uri: Uri): IO[(Status, Json)] =
    app
      .run(Request[IO](method, uri).putHeaders(supervisorBearer))
      .flatMap(response => response.as[Json].map(json => (response.status, json)))

  test("over HTTP, commands answer AWAITING_PROMOTION until the supervisor promotes"):
    for
      (s3log, _) <- InMemoryS3Ops.fresh
      _ <- candidate(s3log).use { rt =>
        for
          app <- serve(rt)
          (refusedStatus, refused) <- addMember(app, "early")
          (_, awaiting) <- admin(app, Method.GET, uri"/__marcel/admin/promotion")
          (promoteStatus, promoted) <- admin(app, Method.POST, uri"/__marcel/admin/promote")
          (_, afterPromote) <- admin(app, Method.GET, uri"/__marcel/admin/promotion")
          (acceptedStatus, _) <- addMember(app, "late")
        yield
          assertEquals(refusedStatus, Status.ServiceUnavailable)
          assertEquals(refused.hcursor.get[String]("error"), Right("AWAITING_PROMOTION"))
          assertEquals(awaiting, Json.obj("status" -> "awaitingPromotion".asJson))
          assertEquals(promoteStatus, Status.Ok)
          assertEquals(promoted, Json.obj("status" -> "promoted".asJson))
          assertEquals(afterPromote, Json.obj("status" -> "promoted".asJson))
          assertEquals(acceptedStatus, Status.Ok)
      }
    yield ()

  test("a served app that promotes at boot accepts commands with no supervisor"):
    for
      (s3log, _) <- InMemoryS3Ops.fresh
      path <- freshPath
      webDir <- IO.blocking(JFiles.createTempDirectory("promotion-spec-web-"))
      status <- MarcelServer
        .run(
          opts(path, Some(s3log)),
          fs2.io.file.Path.fromNioPath(webDir),
          host"127.0.0.1",
          port"0",
          indexRequirement = IndexRequirement.PublishedOrSource,
          promotion = Promotion.AtBoot,
          viewsJar = None
        )
        .use(server => postAddMember(server.address.getPort))
    yield assertEquals(status, Status.Ok.code)

  // Only an app with such a command needs a first administrator.
  private object SignedInSpec extends CommandSpec[Any, Unit, AddMemberArgs, User]:
    override val name: CommandName = CommandName("signed_in")
    def access: AccessRule[Any, Unit, AddMemberArgs, User] =
      AccessRule.authenticated[Any, AddMemberArgs]
    def validate(args: AddMemberArgs, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: AddMemberArgs, db: TypedDb[Any]): List[EventDraft] = Nil

  private object SignedInHandler
      extends CommandHandler[Any, Unit, Any, AddMemberArgs, User](SignedInSpec):
    def handle(args: AddMemberArgs, proof: User, ports: Any)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] = Right(Nil)

  private def accountWriteBeforePromotion(
      route: String,
      allowPublicRegistration: Boolean
  ): IO[(Int, Either[Throwable, String])] =
    for
      (s3log, _) <- InMemoryS3Ops.fresh
      path <- freshPath
      webDir <- IO.blocking(JFiles.createTempDirectory("promotion-spec-web-"))
      answer <- MarcelServer
        .run(
          opts(path, Some(s3log)).copy(
            handlers = List(SignedInHandler),
            authConfig = AuthConfig(
              authSecret,
              allowPublicRegistration = allowPublicRegistration,
              bootstrapToken = Some("token")
            )
          ),
          fs2.io.file.Path.fromNioPath(webDir),
          host"127.0.0.1",
          port"0",
          indexRequirement = IndexRequirement.PublishedOrSource,
          promotion = Promotion.OnRequest,
          viewsJar = None
        )
        .use(server =>
          post(
            server.address.getPort,
            s"/__marcel/auth/$route",
            Json.obj(
              "token" -> "token".asJson,
              "email" -> "ada@example.com".asJson,
              "password" -> "hunter2hunter2".asJson
            )
          )
        )
    yield (answer.statusCode, parse(answer.body).flatMap(_.hcursor.get[String]("error")))

  test("account writes, too, answer AWAITING_PROMOTION until the promotion"):
    for
      signUp <- accountWriteBeforePromotion("register", allowPublicRegistration = true)
      bootstrap <- accountWriteBeforePromotion("bootstrap", allowPublicRegistration = false)
      link <- accountWriteBeforePromotion("administrator-link", allowPublicRegistration = false)
    yield assertEquals(
      List(signUp, bootstrap, link),
      List.fill(3)((503, Right("AWAITING_PROMOTION")))
    )

  private def postAddMember(portNumber: Int): IO[Int] =
    val body = CommandRequest(
      args = Json.obj("name" -> "A".asJson),
      clientReqId = ClientReqId.fresh().value
    ).asJson
    post(portNumber, "/__marcel/commands/add_member", body).map(_.statusCode)

  private def post(portNumber: Int, path: String, body: Json): IO[HttpResponse[String]] =
    IO.blocking {
      val client = HttpClient.newHttpClient()
      try
        val request = HttpRequest
          .newBuilder(JUri.create(s"http://127.0.0.1:$portNumber$path"))
          .header("Content-Type", "application/json")
          .POST(HttpRequest.BodyPublishers.ofString(body.noSpaces))
          .build()
        client.send(request, HttpResponse.BodyHandlers.ofString())
      finally client.close()
    }
