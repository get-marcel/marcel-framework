package marcel.test

import cats.effect.{Deferred, IO, Ref}
import io.circe.Json
import io.circe.parser.decode
import marcel.boot.*
import marcel.core.*
import marcel.policy.*
import marcel.runtime.*
import marcel.runtime.store.{AcquireOutcome, S3EventLog, S3EventLogConfig}
import marcel.server.*
import marcel.codec.Codecs.given
import marcel.effects.CommandPortRegistry
import munit.CatsEffectSuite

import java.nio.file.Files as JFiles
import scala.concurrent.duration.*

class ReloadQuiesceSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 30.seconds

  private val uuid = "11111111-1111-1111-1111-111111111111"

  private val memberDef = EntityDef[Json](
    name = EntityName("member"),
    fields = Map("name" -> FieldDef.Str(required = true))
  )

  private def freshS3: IO[(S3EventLog, InMemoryS3Ops)] = InMemoryS3Ops.fresh

  private def opts(
      s3log: Option[S3EventLog],
      leaseConfig: Option[S3EventLogConfig] = None
  ): IO[RuntimeOptions[Unit, Unit, Unit]] =
    IO(JFiles.createTempFile("reload-quiesce-", ".db")).map { p =>
      RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        dbPath = p,
        entities = List(memberDef),
        ports = (),
        appId = Some(uuid),
        s3EventLog = s3log,
        s3LeaseConfig = leaseConfig
      )
    }

  private def member(name: String): EventDraft =
    EventDraft.EntityCreated(EntityName("member"), Map("name" -> Json.fromString(name)))

  test("quiesce flips isQuiesced, rejects writes, and releases the lease (no TTL wait)") {
    for
      (s3log, _) <- freshS3
      o <- opts(Some(s3log))
      _ <- Runtime.create(o).use { rt =>
        for
          quiescedAtBoot <- rt.isQuiesced
          _ <- rt.append(member("A")) // writer path works under the lease
          _ <- rt.quiesce
          quiescedAfter <- rt.isQuiesced
          writeAfter <- rt.append(member("B")).attempt
          now <- IO.realTime.map(_.toMillis)
          // The lease must already be released: a fresh acquire CAS-bumps to the next epoch instead
          // of returning Held (which would mean the replacement VM waits out the TTL).
          fresh <- s3log.acquireOrFail(uuid, "next-holder", now, 30000L)
        yield
          assert(!quiescedAtBoot, "runtime must not be quiesced at boot")
          assert(quiescedAfter, "runtime must be quiesced after quiesce()")
          assertEquals(
            writeAfter,
            Left(Runtime.QuiescedException),
            s"writes must be rejected with QuiescedException after quiesce, got $writeAfter"
          )
          fresh match
            case AcquireOutcome.Acquired(l) =>
              assert(
                l.epoch >= 2L,
                s"fresh acquire should bump the epoch (released), got ${l.epoch}"
              )
            case other =>
              fail(s"lease was not released — fresh acquire returned $other (expected Acquired)")
      }
    yield ()
  }

  test("quiesce releases the lease even AFTER renewals rotate the ETag (the renew-staleness bug)") {
    // Tiny renew cadence so several renewals fire before we quiesce — the case the first test
    // (quiesce-at-boot) misses. If the renew fiber doesn't republish the rotated lease into
    // `currentLease`, quiesce's If-Match release 412s silently and the fresh acquire below sees the
    // lease still Held (the ~30s stall the PR claims to kill).
    for
      (s3log, _) <- freshS3
      o <- opts(
        Some(s3log),
        Some(S3EventLogConfig(ttlMs = 2000L, renewMs = 80L))
      )
      _ <- Runtime.create(o).use { rt =>
        for
          _ <- IO.sleep(320.millis) // >= ~3 renew cycles
          _ <- rt.quiesce
          now <- IO.realTime.map(_.toMillis)
          fresh <- s3log.acquireOrFail(uuid, "next-holder", now, 30000L)
        yield fresh match
          case AcquireOutcome.Acquired(l) =>
            assert(
              l.epoch >= 2L,
              s"released after renewals → fresh acquire bumps epoch, got ${l.epoch}"
            )
          case other =>
            fail(
              s"lease NOT released after renewals — fresh acquire got $other (renew-staleness bug)"
            )
      }
    yield ()
  }

  test(
    "unquiesce waits out a dead replacement's unreleased lease and resumes writes under the NEW epoch"
  ) {
    // The failed-overlap-reload recovery, common case: the replacement
    // VM CAS-acquired epoch 2 and died abruptly BEFORE shipping anything (health-check timeout /
    // OOM during replay — migrations only ship after replay), WITHOUT releasing the lease.
    // `unquiesce` must wait out that lease's TTL, re-acquire at epoch 3, re-claim HEAD, and resume
    // writes — and the resumed writer's segments must be keyed by the NEW epoch (the shipper reads
    // the epoch from the head Ref, not the boot-time constant): a stale boot-epoch key would lose
    // any future higher-epoch tie-break in chooseChain.
    for
      (s3log, s3) <- freshS3
      o <- opts(
        Some(s3log),
        Some(S3EventLogConfig(ttlMs = 2000L, renewMs = 80L))
      )
      _ <- Runtime.create(o).use { rt =>
        for
          _ <- rt.append(member("A")) // seq 1, shipped under epoch 1
          _ <- rt.quiesce
          // Simulate the replacement VM's short life: acquire epoch 2 (the quiesce released epoch
          // 1) — and die before claiming HEAD or shipping, without releasing the lease.
          now <- IO.realTime.map(_.toMillis)
          deadLease <- s3log.acquireOrFail(uuid, "dead-replacement", now, 700L).flatMap {
            case AcquireOutcome.Acquired(l) => IO.pure(l)
            case other => IO.raiseError(new RuntimeException(s"expected Acquired, got $other"))
          }
          // Recovery: waits out the dead lease's 700ms TTL, re-acquires at epoch 3, resumes writes.
          resumed <- rt.unquiesce
          quiescedAfter <- rt.isQuiesced
          _ <- rt.append(member("B")) // the resumed writer's seq 2 — must ship under epoch 3
          tail <- s3log.readContiguousTail(uuid)
          keys <- s3.list("").map(_.filter(_.contains("/seg-")))
          heldNow <- IO.realTime.map(_.toMillis)
          held <- s3log.acquireOrFail(uuid, "other", heldNow, 30000L)
        yield
          assert(resumed, "unquiesce must confirm writes resumed")
          assert(!quiescedAfter, "runtime must not be quiesced after unquiesce")
          assert(deadLease.epoch >= 2L)
          assertEquals(tail.size, 2, s"canonical tail must be [A, B], got ${tail.size} events")
          assert(
            keys.exists(_.contains(s"/${deadLease.epoch + 1}/seg-2-2")),
            s"the resumed writer's segment must be keyed by the re-acquired epoch " +
              s"${deadLease.epoch + 1}, got keys: $keys"
          )
          held match
            case AcquireOutcome.Held(_) => ()
            case other =>
              fail(s"the resumed writer must hold+renew the lease again, got $other")
      }
    yield ()
  }

  test(
    "unquiesce REFUSES when the dead replacement shipped events (diverged canonical tail stays reads-only)"
  ) {
    // The divergence guard (codex review of PR #242): the replacement got far enough to SHIP (its
    // boot delta at seq 2) before dying. The spared old runtime's state does NOT contain that
    // event, so resuming its writer would fork the log — its next write would re-use seq 2 under a
    // higher epoch, shadowing an event that is already canonical (and if it stopped before writing,
    // the next boot would replay the dead build's events into the old build). unquiesce must
    // detect HEAD's lastSeq beyond its own baseline, release the just-acquired lease, and STAY
    // quiesced.
    val deadEventId = "019ecc8f-c1cd-7fc2-ace1-f9f023163999"
    val deadEvent = decode[Event](
      s"""{"kind":"command.invoked","id":"$deadEventId","t":1,"txn":"$deadEventId","causation":null,"name":"X","args":{},"actor":null,"clientReqId":"c"}"""
    ).fold(e => throw new RuntimeException(e.toString), identity)
    for
      (s3log, _) <- freshS3
      o <- opts(
        Some(s3log),
        Some(S3EventLogConfig(ttlMs = 2000L, renewMs = 80L))
      )
      _ <- Runtime.create(o).use { rt =>
        for
          _ <- rt.append(member("A")) // seq 1, shipped under epoch 1
          _ <- rt.quiesce
          // The replacement's longer life: acquire epoch 2, claim HEAD, advance it and ship a
          // boot-delta segment at seq 2 — then die without releasing the lease.
          now <- IO.realTime.map(_.toMillis)
          deadLease <- s3log.acquireOrFail(uuid, "dead-replacement", now, 700L).flatMap {
            case AcquireOutcome.Acquired(l) => IO.pure(l)
            case other => IO.raiseError(new RuntimeException(s"expected Acquired, got $other"))
          }
          deadHead <- s3log.claimHead(uuid, deadLease.epoch, durableTailSeq = 1L).flatMap {
            case Right(h) => IO.pure(h)
            case Left(f) => IO.raiseError(new RuntimeException(s"dead claimHead failed: $f"))
          }
          _ <- s3log.advanceHead(uuid, deadHead, lastSeq = 2L)
          _ <- s3log.seedSegment(uuid, deadLease.epoch, 2L, 2L, List(deadEvent))
          resumed <- rt.unquiesce
          quiescedAfter <- rt.isQuiesced
          writeAfter <- rt.append(member("B")).attempt
          tail <- s3log.readContiguousTail(uuid)
          freshNow <- IO.realTime.map(_.toMillis)
          fresh <- s3log.acquireOrFail(uuid, "next-holder", freshNow, 30000L)
        yield
          assert(!resumed, "unquiesce must REFUSE on a diverged canonical tail")
          assert(quiescedAfter, "runtime must STAY quiesced after the refusal")
          assertEquals(
            writeAfter,
            Left(Runtime.QuiescedException),
            s"writes must stay rejected after a refused unquiesce, got $writeAfter"
          )
          assert(
            tail.exists(_.envelope.id.value == deadEventId),
            "the shipped dead-replacement event stays canonical (nothing overwrote it)"
          )
          // The refusal must release the lease unquiesce briefly took, so a future (successful)
          // reload's VM acquires with no TTL wait.
          fresh match
            case AcquireOutcome.Acquired(_) => ()
            case other =>
              fail(s"refused unquiesce must release its lease — fresh acquire got $other")
      }
    yield ()
  }

  test("unquiesce is an idempotent no-op when the runtime is not quiesced") {
    for
      (s3log, _) <- freshS3
      o <- opts(Some(s3log))
      _ <- Runtime.create(o).use { rt =>
        for
          resumed <- rt.unquiesce
          quiescedAfter <- rt.isQuiesced
          write <- rt.append(member("A")).attempt
        yield
          assert(resumed, "unquiesce on a non-quiesced runtime must report writes accepted")
          assert(!quiescedAfter)
          assert(write.isRight, s"writes must keep working, got $write")
      }
    yield ()
  }

  test("a quiesce cancelled while an append holds the writer lock leaves writes open") {
    for
      reached <- Deferred[IO, Unit]
      gate <- Deferred[IO, Unit]
      isFirstAppend <- Ref.of[IO, Boolean](true)
      holdFirstAppend = isFirstAppend
        .getAndSet(false)
        .flatMap(isFirst => if isFirst then reached.complete(()) *> gate.get else IO.unit)
      o <- opts(None).map(_.copy(beforeShipQueueHandoff = holdFirstAppend))
      _ <- Runtime.create(o).use { rt =>
        for
          pending <- rt.append(member("A")).start
          _ <- reached.get
          quiescing <- rt.quiesce.start
          _ <- IO.sleep(100.millis)
          cancelling <- quiescing.cancel.start
          cancelled <- cancelling.join.timeout(2.seconds).attempt
          quiescedAfterCancel <- rt.isQuiesced
          _ <- gate.complete(())
          _ <- pending.joinWithNever
          write <- rt.append(member("B")).attempt
        yield
          assert(cancelled.isRight, s"the cancel waited for the writer lock: $cancelled")
          assert(!quiescedAfterCancel, "a quiesce cancelled before closing writes quiesced")
          assert(write.isRight, s"writes must stay open, got $write")
      }
    yield ()
  }

  test("a quiesced runtime renews its lease only while quiesce drains writes") {
    val states = List(
      WriterState.AwaitingPromotion,
      WriterState.Writer,
      WriterState.Quiesced,
      WriterState.QuiescedBeforePromotion
    )
    assertEquals(
      states.map(_.shouldRenewLease(isQuiesceDraining = false)),
      List(true, true, false, false)
    )
    assertEquals(states.map(_.shouldRenewLease(isQuiesceDraining = true)), List.fill(4)(true))
  }

  test("concurrent unquiesce calls are idempotent with the S3 durability flip OFF") {
    for
      o <- opts(None)
      _ <- Runtime.create(o).use { rt =>
        for
          _ <- rt.quiesce
          rejected <- rt.append(member("A")).attempt
          resumed <- IO.both(rt.unquiesce, rt.unquiesce)
          accepted <- rt.append(member("B")).attempt
        yield
          assertEquals(rejected, Left(Runtime.QuiescedException))
          assertEquals(resumed, (true, true), "both duplicate unquiesce calls must succeed")
          assert(accepted.isRight, s"writes must resume after unquiesce, got $accepted")
      }
    yield ()
  }
