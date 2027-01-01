package marcel.test

import cats.effect.{Deferred, IO, Ref as CatsRef}
import cats.syntax.all.*
import scala.concurrent.duration.*
import io.circe.{Codec, Json}
import marcel.boot.*
import marcel.core.*
import marcel.forms.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.runtime.store.{EventStore, LoggedEvents, Shipper}
import marcel.server.*
import marcel.sync.*
import marcel.effects.{Clock, CommandPortRegistry}

import java.nio.file.Files as JFiles
import java.nio.file.Path
import munit.CatsEffectSuite

class EphemeralEntitySpec extends CatsEffectSuite:

  final case class MoveCursorArgs(x: Int) derives Codec.AsObject
  final case class CreateThingArgs(name: String) derives Codec.AsObject
  final case class CreateBothArgs(name: String, x: Int) derives Codec.AsObject

  private val cursorEntity = EntityName("cursor")
  private val thingEntity = EntityName("thing")

  private object MoveCursorSpec extends CommandSpec[Any, Unit, MoveCursorArgs, Unit]:
    override val name: CommandName = CommandName("move_cursor")
    def access: AccessRule[Any, Unit, MoveCursorArgs, Unit] = AccessRule.public[Any, MoveCursorArgs]
    def validate(args: MoveCursorArgs, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: MoveCursorArgs, db: TypedDb[Any]) =
      List(EventDraft.EntityCreated(cursorEntity, Map("x" -> Json.fromInt(args.x))))

  object MoveCursor extends CommandHandler[Any, Unit, Any, MoveCursorArgs, Unit](MoveCursorSpec):
    def handle(args: MoveCursorArgs, proof: Unit, ports: Any)(using db: TypedDb[Any]) =
      Right(List(EventDraft.EntityCreated(cursorEntity, Map("x" -> Json.fromInt(args.x)))))

  private object CreateThingSpec extends CommandSpec[Any, Unit, CreateThingArgs, Unit]:
    override val name: CommandName = CommandName("create_thing")
    def access: AccessRule[Any, Unit, CreateThingArgs, Unit] =
      AccessRule.public[Any, CreateThingArgs]
    def validate(args: CreateThingArgs, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: CreateThingArgs, db: TypedDb[Any]) =
      List(EventDraft.EntityCreated(thingEntity, Map("name" -> Json.fromString(args.name))))

  object CreateThing extends CommandHandler[Any, Unit, Any, CreateThingArgs, Unit](CreateThingSpec):
    def handle(args: CreateThingArgs, proof: Unit, ports: Any)(using db: TypedDb[Any]) =
      Right(
        List(
          EventDraft.EntityCreated(thingEntity, Map("name" -> Json.fromString(args.name)))
        )
      )

  private object CreateBothSpec extends CommandSpec[Any, Unit, CreateBothArgs, Unit]:
    override val name: CommandName = CommandName("create_both")
    def access: AccessRule[Any, Unit, CreateBothArgs, Unit] = AccessRule.public[Any, CreateBothArgs]
    def validate(args: CreateBothArgs, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: CreateBothArgs, db: TypedDb[Any]) = Nil

  object CreateBoth extends CommandHandler[Any, Unit, Any, CreateBothArgs, Unit](CreateBothSpec):
    def handle(args: CreateBothArgs, proof: Unit, ports: Any)(using db: TypedDb[Any]) =
      Right(
        List(
          EventDraft.EntityCreated(thingEntity, Map("name" -> Json.fromString(args.name))),
          EventDraft.EntityCreated(cursorEntity, Map("x" -> Json.fromInt(args.x)))
        )
      )

  private val cursorDef =
    EntityDef[Json](
      name = cursorEntity,
      fields = Map("x" -> FieldDef.Num(required = true, kind = NumberKind.Decimal)),
      ephemeral = true
    )

  private val thingDef =
    EntityDef[Json](name = thingEntity, fields = Map("name" -> FieldDef.Str(required = true)))

  private def opts(p: Path): RuntimeOptions[Unit, Unit, Unit] =
    RuntimeOptions[Unit, Unit, Unit](
      appPublicUrl = AppPublicUrl.forScenarios,
      commandPorts = CommandPortRegistry(()),
      readPolicy = ReadPolicy.denyAll,
      authContextEncoder = io.circe.Encoder.encodeUnit,
      dbPath = p,
      entities = List(cursorDef, thingDef),
      ports = (),
      handlers = List(MoveCursor, CreateThing, CreateBoth)
    )

  private def freshPath: IO[Path] = IO(JFiles.createTempFile("ephemeral-spec-", ".db"))

  private def rows(db: RawDb, entity: EntityName): Map[Ref, Map[String, Json]] =
    db.getOrElse(entity, Map.empty)

  private def createsOf(events: List[Event], entity: EntityName): Int =
    events.count {
      case Event.EntityCreated(_, e, _, _, _) => e == entity
      case _ => false
    }

  test("ephemeral-only command: row lands in the projection but NOTHING is persisted") {
    for
      p <- freshPath
      state <- Runtime.create(opts(p)).use { rt =>
        rt.invoke(MoveCursor, MoveCursorArgs(42), clientReqId = ClientReqId("c1")) *> rt.state.map(
          rowsInMemory
        )
      }
      persisted <- EventStore.readAll(p)
    yield
      assertEquals(rows(state, cursorEntity).size, 1, "cursor row must be in the projection")
      assertEquals(
        persisted,
        Nil,
        "ephemeral-only command must persist nothing (not even CommandInvoked)"
      )
  }

  test("durable command persists CommandInvoked + EntityCreated as usual") {
    for
      p <- freshPath
      state <- Runtime.create(opts(p)).use { rt =>
        rt.invoke(
          CreateThing,
          CreateThingArgs("alpha"),
          clientReqId = ClientReqId("c1")
        ) *> rt.state.map(rowsInMemory)
      }
      persisted <- EventStore.readAll(p)
    yield
      assertEquals(rows(state, thingEntity).size, 1)
      assertEquals(createsOf(persisted, thingEntity), 1, "durable create must be persisted")
      assert(
        persisted.exists { case _: Event.CommandInvoked => true; case _ => false },
        "durable command keeps its CommandInvoked"
      )
  }

  test("mixed batch persists only the durable slice; both rows are in the projection") {
    for
      p <- freshPath
      state <- Runtime.create(opts(p)).use { rt =>
        rt.invoke(
          CreateBoth,
          CreateBothArgs("beta", 7),
          clientReqId = ClientReqId("c1")
        ) *> rt.state.map(rowsInMemory)
      }
      persisted <- EventStore.readAll(p)
    yield
      assertEquals(rows(state, thingEntity).size, 1, "durable row in projection")
      assertEquals(rows(state, cursorEntity).size, 1, "ephemeral row in projection")
      assertEquals(createsOf(persisted, thingEntity), 1, "durable create persisted")
      assertEquals(createsOf(persisted, cursorEntity), 0, "ephemeral create NOT persisted")
      assert(
        persisted.exists { case _: Event.CommandInvoked => true; case _ => false },
        "mixed command keeps its CommandInvoked (it has durable work)"
      )
  }

  test("a mixed batch keeps its ephemeral rows out of S3, and the app writes on after a restart"):
    InMemoryS3Ops.fresh.flatMap { (s3log, _) =>
      def onFreshDisk = freshPath.map(path =>
        opts(path).copy(s3EventLog = Some(s3log), appId = Some("ephemeral-app"))
      )
      for
        first <- onFreshDisk
        _ <- Runtime
          .create(first)
          .use(_.invoke(CreateBoth, CreateBothArgs("beta", 7), clientReqId = ClientReqId("c1")))
        second <- onFreshDisk
        state <- Runtime.create(second).use { rt =>
          rt.invoke(CreateThing, CreateThingArgs("gamma"), clientReqId = ClientReqId("c2")) *>
            rt.state.map(rowsInMemory)
        }
      yield
        assertEquals(rows(state, thingEntity).size, 2)
        assertEquals(rows(state, cursorEntity).size, 0)
    }

  test("commits that wait for S3 become one HEAD write and replay on a fresh disk"):
    val appId = "grouping-app"
    def create(runtime: Runtime[IO, Unit, Unit, Unit], name: String) =
      runtime.invoke(CreateThing, CreateThingArgs(name), clientReqId = ClientReqId(name))
    def names(db: RawDb) = rows(db, thingEntity).values.map(_("name")).toSet
    for
      (_, objects) <- InMemoryS3Ops.fresh
      isHolding <- CatsRef.of[IO, Boolean](false)
      reached <- Deferred[IO, Unit]
      release <- Deferred[IO, Unit]
      written <- CatsRef.of[IO, List[String]](Nil)
      s3log = FaultyS3Ops.over(objects) { call =>
        val isShipWrite = call match
          case FaultyS3Ops.Call.Put(_) => call.isSegment || call.isHead
          case FaultyS3Ops.Call.Get(_) => false
        (written.update(_ :+ call.key) *>
          isHolding.get.flatMap(IO.whenA(_)(reached.complete(()) *> release.get)))
          .whenA(isShipWrite)
          .as(FaultyS3Ops.Fault.Pass)
      }
      onFreshDisk = freshPath.map(path =>
        opts(path).copy(s3EventLog = Some(s3log), appId = Some(appId), shipQueueMaxInflight = 5)
      )
      first <- onFreshDisk
      _ <- Runtime.create(first).use { runtime =>
        val rowCount = runtime.writerDb.map(db => rowsInMemory(db.rawDb).values.map(_.size).sum)
        def queue(write: IO[Any], rowsAfter: Int) =
          write.start <* rowCount.iterateUntil(_ == rowsAfter)
        for
          rowsAtBoot <- rowCount
          _ <- written.set(Nil) *> isHolding.set(true)
          alone <- create(runtime, "alone").start
          _ <- reached.get
          durable <- queue(create(runtime, "durable"), rowsAtBoot + 2)
          mixed <- queue(
            runtime
              .invoke(CreateBoth, CreateBothArgs("mixed", 7), clientReqId = ClientReqId("mixed")),
            rowsAtBoot + 4
          )
          last <- queue(create(runtime, "last"), rowsAtBoot + 5)
          // Its row in the writer's state means `last` is in the ship queue.
          live <- queue(
            runtime.invoke(MoveCursor, MoveCursorArgs(8), clientReqId = ClientReqId("live")),
            rowsAtBoot + 6
          )
          _ <- release.complete(())
          _ <- alone.joinWithNever
          _ <- List(durable, mixed, last, live).traverse_(_.joinWithNever)
        yield ()
      }
      writes <- written.get
      logged <- EventStore.readAll(first.dbPath)
      shipped <- s3log.readContiguousTail(appId)
      second <- onFreshDisk
      state <- Runtime.create(second).use { runtime =>
        create(runtime, "after restart") *> runtime.state.map(rowsInMemory)
      }
      loggedAfterRestart <- EventStore.readAll(second.dbPath)
      shippedAfterRestart <- s3log.readContiguousTail(appId)
    yield
      assertEquals(writes, List.fill(2)(s"$appId/HEAD"))
      assertEquals(shipped, logged)
      assertEquals(
        names(state),
        Set("alone", "durable", "mixed", "last", "after restart").map(Json.fromString)
      )
      assertEquals(rows(state, cursorEntity).size, 0)
      assertEquals(shippedAfterRestart, loggedAfterRestart)

  test("restart forgets ephemeral rows and replays durable ones") {
    for
      p <- freshPath
      _ <- Runtime.create(opts(p)).use { rt =>
        rt.invoke(CreateThing, CreateThingArgs("alpha"), clientReqId = ClientReqId("c1")) *>
          rt.invoke(MoveCursor, MoveCursorArgs(42), clientReqId = ClientReqId("c2")).void
      }
      reopened <- Runtime.create(opts(p)).use(_.state.map(rowsInMemory))
    yield
      assertEquals(rows(reopened, thingEntity).size, 1, "durable row survives restart via replay")
      assertEquals(rows(reopened, cursorEntity).size, 0, "ephemeral row is gone after restart")
  }

  test("direct appendBatch path also skips the log for ephemeral mutations") {
    // The reaper cron / event-job handlers emit through the internal append path, not `invoke`.
    // The ephemeral partition must apply there too — otherwise a reaper's deletes (or a handler's
    // ephemeral writes) would be durably logged and replayed after restart.
    for
      p <- freshPath
      state <- Runtime.create(opts(p)).use { rt =>
        rt.appendBatch(List(EventDraft.EntityCreated(cursorEntity, Map("x" -> Json.fromInt(9))))) *>
          rt.state.map(rowsInMemory)
      }
      persisted <- EventStore.readAll(p)
    yield
      assertEquals(rows(state, cursorEntity).size, 1, "ephemeral row is in the projection")
      assertEquals(createsOf(persisted, cursorEntity), 0, "ephemeral create NOT persisted")
      assertEquals(persisted, Nil, "an ephemeral-only internal batch persists nothing")
  }

  test("published snapshot retains live rows at an unchanged durable cursor"):
    for
      path <- freshPath
      result <- Runtime.create(opts(path)).use { runtime =>
        runtime.subscribePublished().use { publications =>
          for
            initial <- runtime.publishedState
            next <- publications.take(1).compile.lastOrError.start
            _ <- runtime.invoke(
              MoveCursor,
              MoveCursorArgs(42),
              clientReqId = ClientReqId("published-live")
            )
            publication <- next.joinWithNever
            snapshot <- runtime.snapshot
            published <- runtime.publishedState
          yield (initial, publication, snapshot, published)
        }
      }
      log <- EventStore.readAll(path)
    yield
      val (initial, publication, snapshot, published) = result
      assertEquals(publication.basePosition, initial.position)
      assertEquals(
        publication.position,
        initial.position.copy(revision = initial.position.revision.next)
      )
      assertEquals(snapshot._2, initial.cursor)
      assertEquals(snapshot._1, publication.commit.after)
      assertEquals(published.rows, snapshot._1)
      assertEquals(
        rows(snapshot._1, cursorEntity).values.toList.map(_("x")),
        List(Json.fromInt(42))
      )
      assertEquals(log, Nil)

  test("snapshot excludes speculative durable and live rows until ordered acknowledgment"):
    for
      path <- freshPath
      shipStarted <- Deferred[IO, Unit]
      acknowledge <- Deferred[IO, Unit]
      shipper = new Shipper:
        def ship(logged: LoggedEvents): IO[Unit] =
          shipStarted.complete(()).void *> acknowledge.get
      _ <- Runtime
        .create(opts(path).copy(shipperOverride = Some(shipper), shipQueueMaxInflight = 2))
        .use { runtime =>
          runtime.subscribePublished().use { stream =>
            def awaitLiveHead: IO[Unit] = runtime.writerDb.map(_.rawDb).flatMap { head =>
              if rows(head, cursorEntity).nonEmpty then IO.unit
              else IO.cede *> awaitLiveHead
            }
            for
              initial <- runtime.publishedState
              publications <- stream.take(2).compile.toList.start
              durable <- runtime
                .invoke(
                  CreateThing,
                  CreateThingArgs("durable"),
                  clientReqId = ClientReqId("pending-durable")
                )
                .start
              _ <- shipStarted.get
              live <- runtime
                .invoke(MoveCursor, MoveCursorArgs(7), clientReqId = ClientReqId("pending-live"))
                .start
              _ <- awaitLiveHead
              pendingSnapshot <- runtime.publishedState
              _ <- acknowledge.complete(())
              _ <- durable.joinWithNever
              _ <- live.joinWithNever
              published <- publications.joinWithNever
              snapshot <- runtime.publishedState
            yield
              assertEquals(pendingSnapshot, initial)
              assertEquals(published.map(_.position.revision.toString), List("1", "2"))
              assertEquals(published.last.basePosition, published.head.position)
              assertEquals(published.last.commit.cursor, published.head.commit.cursor)
              assertEquals(snapshot.rows, published.last.commit.after)
              assertEquals(
                rows(snapshot.rows, thingEntity).values.toList.map(_("name")),
                List(Json.fromString("durable"))
              )
              assertEquals(
                rows(snapshot.rows, cursorEntity).values.toList.map(_("x")),
                List(Json.fromInt(7))
              )
          }
        }
    yield ()

  test("live-only command returns its exact publication and dedup does not publish again"):
    for
      path <- freshPath
      result <- Runtime.create(opts(path)).use { runtime =>
        val invoke = runtime.invokeByNameCommit(
          CommandName("move_cursor"),
          Json.obj("x" -> Json.fromInt(4)),
          clientReqId = ClientReqId("live-dedup")
        )
        for
          initial <- runtime.publishedState
          first <- invoke
          published <- runtime.publishedState
          duplicate <- invoke
          afterDuplicate <- runtime.publishedState
        yield (initial, first, published, duplicate, afterDuplicate)
      }
    yield
      val (initial, first, published, duplicate, afterDuplicate) = result
      assertEquals(first.publication, Some(PublicationSpan(initial.position, published.position)))
      assertEquals(published.position.revision.toString, "1")
      assertEquals(duplicate, first)
      assertEquals(afterDuplicate, published)
      assertEquals(
        rows(published.rows, cursorEntity).values.toList.map(_("x")),
        List(Json.fromInt(4))
      )

  test("a live-only command sent at once from many places under one id applies once"):
    for
      path <- freshPath
      (answers, cursors) <- Runtime.create(opts(path)).use { runtime =>
        (1 to 50).toList
          .parTraverse(_ =>
            runtime.invokeByNameCommit(
              CommandName("move_cursor"),
              Json.obj("x" -> Json.fromInt(4)),
              clientReqId = ClientReqId("live-raced")
            )
          )
          .map(_.map(commit => (commit.events, commit.publication)))
          .product(runtime.state.map(rows(_, cursorEntity).size))
      }
    yield
      assertEquals(answers.distinct.size, 1)
      assertEquals(cursors, 1)

  test("pending durable and live-only retries return the original positioned publication"):
    for
      path <- freshPath
      shipStarted <- Deferred[IO, Unit]
      acknowledge <- Deferred[IO, Unit]
      shipper = new Shipper:
        def ship(logged: LoggedEvents): IO[Unit] =
          shipStarted.complete(()).void *> acknowledge.get
      _ <- Runtime
        .create(opts(path).copy(shipperOverride = Some(shipper), shipQueueMaxInflight = 2))
        .use { runtime =>
          val durable = runtime.invokeByNameCommit(
            CommandName("create_thing"),
            Json.obj("name" -> Json.fromString("once")),
            clientReqId = ClientReqId("pending-positioned-durable")
          )
          val live = runtime.invokeByNameCommit(
            CommandName("move_cursor"),
            Json.obj("x" -> Json.fromInt(8)),
            clientReqId = ClientReqId("pending-positioned-live")
          )
          def awaitLiveHead: IO[Unit] = runtime.writerDb.map(_.rawDb).flatMap { head =>
            if rows(head, cursorEntity).nonEmpty then IO.unit
            else IO.cede *> awaitLiveHead
          }
          for
            originalDurable <- durable.start
            _ <- shipStarted.get
            originalLive <- live.start
            _ <- awaitLiveHead
            duplicateDurable <- durable.start
            duplicateLive <- live.start
            beforeAck <- duplicateLive.join.timeout(300.millis).attempt
            _ <- acknowledge.complete(())
            firstDurable <- originalDurable.joinWithNever
            firstLive <- originalLive.joinWithNever
            pendingDurable <- duplicateDurable.joinWithNever
            pendingLive <- duplicateLive.joinWithNever
            settledDurable <- durable
            settledLive <- live
            published <- runtime.publishedState
          yield
            assert(beforeAck.isLeft)
            assertEquals(firstDurable.publication.map(_.position.revision.toString), Some("1"))
            assertEquals(firstLive.publication.map(_.position.revision.toString), Some("2"))
            assertEquals(pendingDurable, firstDurable)
            assertEquals(settledDurable, firstDurable)
            assertEquals(pendingLive, firstLive)
            assertEquals(settledLive, firstLive)
            assertEquals(published.position.revision.toString, "2")
            assertEquals(
              rows(published.rows, thingEntity).values.toList.map(_("name")),
              List(Json.fromString("once"))
            )
            assertEquals(
              rows(published.rows, cursorEntity).values.toList.map(_("x")),
              List(Json.fromInt(8))
            )
        }
    yield ()
