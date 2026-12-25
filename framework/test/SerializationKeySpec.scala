package marcel.test

import cats.effect.{Deferred, IO}
import cats.syntax.all.*
import io.circe.{Codec, Json}
import marcel.boot.*
import marcel.core.*
import marcel.forms.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.runtime.store.Shipper
import marcel.server.*
import marcel.effects.{Clock, CommandPortRegistry}
import munit.CatsEffectSuite

import java.nio.file.Files as JFiles
import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.AtomicBoolean
import scala.concurrent.duration.*

/** `CommandSpec.serializationKey` — opt-in keyed mutual exclusion around the whole optimistic round
  * loop. Same key: strictly serial, handler body included. Different keys / no key: unaffected. Key
  * released even when the handler throws.
  */
class SerializationKeySpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 60.seconds

  private val memberName = EntityName("member")
  private val memberDef = EntityDef[Json](
    name = memberName,
    fields = Map("name" -> FieldDef.Str(required = true))
  )

  final case class KeyArgs(name: String, key: String) derives Codec.AsObject

  private def keyedSpec(commandName: String): CommandSpec[Any, Unit, KeyArgs, Unit] =
    new CommandSpec[Any, Unit, KeyArgs, Unit]:
      override val name: CommandName = CommandName(commandName)
      def access: AccessRule[Any, Unit, KeyArgs, Unit] = AccessRule.public[Any, KeyArgs]
      def validate(args: KeyArgs, db: TypedDb[Any], clock: Clock) = Nil
      def optimisticHint(args: KeyArgs, db: TypedDb[Any]) = Nil
      override def serializationKey(args: KeyArgs): Option[String] = Some(args.key)

  private def createDraft(name: String): EventDraft =
    EventDraft.EntityCreated(memberName, Map("name" -> Json.fromString(name)))

  /** Throws on overlap: `inFlight` flips true for the duration of every handler run, so two
    * same-key invocations interleaving turn into a HANDLER_THREW rejection (test failure).
    */
  final class ExclusiveHandler(
      handlerSpec: CommandSpec[Any, Unit, KeyArgs, Unit],
      inFlight: AtomicBoolean
  ) extends CommandHandler[Any, Unit, Any, KeyArgs, Unit](handlerSpec):
    def handle(args: KeyArgs, proof: Unit, ports: Any)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      if inFlight.getAndSet(true) then
        throw new IllegalStateException(s"interleaved handler execution for key=${args.key}")
      Thread.sleep(20) // widen the overlap window
      inFlight.set(false)
      Right(List(createDraft(args.name)))

  /** Parks until the gate opens (per-invocation latches passed through mutable cells keyed by args
    * would be overkill — one shared gate per handler instance is enough here).
    */
  final class GatedHandler(
      handlerSpec: CommandSpec[Any, Unit, KeyArgs, Unit],
      started: CountDownLatch,
      gate: CountDownLatch
  ) extends CommandHandler[Any, Unit, Any, KeyArgs, Unit](handlerSpec):
    def handle(args: KeyArgs, proof: Unit, ports: Any)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      started.countDown()
      gate.await()
      Right(List(createDraft(args.name)))

  final class ThrowingHandler(
      handlerSpec: CommandSpec[Any, Unit, KeyArgs, Unit]
  ) extends CommandHandler[Any, Unit, Any, KeyArgs, Unit](handlerSpec):
    def handle(args: KeyArgs, proof: Unit, ports: Any)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      if args.name == "boom" then throw new IllegalStateException("kaboom")
      Right(List(createDraft(args.name)))

  private def freshOpts(
      handlers: List[CommandHandler[?, Unit, Any, ?, ?]]
  ): IO[RuntimeOptions[Unit, Unit, Unit]] =
    IO(JFiles.createTempDirectory("serialization-key-spec-").resolve("app.db")).map { p =>
      RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        dbPath = p,
        entities = List(memberDef),
        ports = (),
        handlers = handlers
      )
    }

  test("same key: invocations run strictly one at a time (no interleaved handler execution)") {
    val inFlight = new AtomicBoolean(false)
    val exclusive = new ExclusiveHandler(keyedSpec("exclusive"), inFlight)
    for
      opts <- freshOpts(List(exclusive))
      _ <- Runtime.create(opts).use { rt =>
        for
          _ <- (1 to 6).toList.parTraverse_ { i =>
            rt.invoke(
              exclusive,
              KeyArgs(s"m-$i", key = "cart:42"),
              clientReqId = ClientReqId(s"excl-$i")
            )
          }
          db <- rt.state
        yield assertEquals(db.getOrElse(memberName, Map.empty).size, 6)
      }
    yield ()
  }

  test(
    "production defaults: a parked handler queues its key but does not reserve ship admission"
  ) {
    val started = new CountDownLatch(1)
    val gate = new CountDownLatch(1)
    val gated = new GatedHandler(keyedSpec("gated"), started, gate)
    val inFlight = new AtomicBoolean(false)
    val exclusive = new ExclusiveHandler(keyedSpec("exclusive"), inFlight)
    for
      opts <- freshOpts(List(gated, exclusive))
      _ <- Runtime.create(opts).use { rt =>
        for
          fiberA <- rt
            .invoke(gated, KeyArgs("a", key = "k1"), clientReqId = ClientReqId("a"))
            .start
          _ <- IO.blocking(started.await())
          // Same key: must NOT complete while A holds the key.
          fiberSame <- rt
            .invoke(exclusive, KeyArgs("queued", key = "k1"), clientReqId = ClientReqId("q"))
            .start
          queued <- fiberSame.join.timeout(500.millis).attempt
          _ = assert(queued.isLeft, "same-key invocation must queue behind the parked handler")
          // Different key: completes while A is still parked. RuntimeOptions uses the production
          // default of one ship admission slot, which must be acquired only after handler work.
          _ <- rt
            .invoke(exclusive, KeyArgs("free", key = "k2"), clientReqId = ClientReqId("f"))
            .timeout(10.seconds)
          _ <- IO(gate.countDown())
          _ <- fiberA.joinWithNever
          _ <- fiberSame.joinWithNever
          db <- rt.state
        yield assertEquals(db.getOrElse(memberName, Map.empty).size, 3)
      }
    yield ()
  }

  test("an unresolved canonical ship prevents a later handler body from starting") {
    val handlerStarted = new CountDownLatch(1)
    val handler = new GatedHandler(
      keyedSpec("settled-snapshot"),
      handlerStarted,
      new CountDownLatch(0)
    )
    for
      shipStarted <- Deferred[IO, Unit]
      releaseShip <- Deferred[IO, Unit]
      shipper = new Shipper:
        def ship(firstSeq: Long, lastSeq: Long, events: List[Event]) =
          shipStarted.complete(()).void *> releaseShip.get
      base <- freshOpts(List(handler))
      _ <- Runtime.create(base.copy(shipperOverride = Some(shipper))).use { rt =>
        for
          unresolved <- rt.appendBatch(List(createDraft("unresolved"))).start
          _ <- shipStarted.get.timeout(2.seconds)
          later <- rt
            .invoke(
              handler,
              KeyArgs("after-ack", key = "later"),
              clientReqId = ClientReqId("after-ack")
            )
            .start
          startedEarly <- IO.blocking(handlerStarted.await(300L, TimeUnit.MILLISECONDS))
          _ <- releaseShip.complete(())
          _ <- unresolved.joinWithNever.timeout(2.seconds)
          _ <- later.joinWithNever.timeout(2.seconds)
        yield
          assert(!startedEarly, "handler must wait for a canonically settled snapshot")
          assertEquals(handlerStarted.getCount, 0L, "handler must start after the ship ack")
      }
    yield ()
  }

  test("a poisoned runtime rejects an invocation before its handler body starts") {
    val handlerStarted = new CountDownLatch(1)
    val handler = new GatedHandler(
      keyedSpec("poisoned-snapshot"),
      handlerStarted,
      new CountDownLatch(0)
    )
    val boom = new RuntimeException("canonical ship failed")
    val shipper = new Shipper:
      def ship(firstSeq: Long, lastSeq: Long, events: List[Event]) = IO.raiseError(boom)
    for
      base <- freshOpts(List(handler))
      _ <- Runtime.create(base.copy(shipperOverride = Some(shipper))).use { rt =>
        for
          failed <- rt.appendBatch(List(createDraft("poison"))).attempt
          rejected <- rt
            .invoke(
              handler,
              KeyArgs("must-not-run", key = "poisoned"),
              clientReqId = ClientReqId("poisoned")
            )
            .attempt
        yield
          assertEquals(failed, Left(boom))
          assert(rejected.left.exists(_.isInstanceOf[Runtime.WritePoisonedException]))
          assertEquals(handlerStarted.getCount, 1L)
      }
    yield ()
  }

  test("key released when the handler throws: the next same-key invocation proceeds") {
    val throwing = new ThrowingHandler(keyedSpec("throwing"))
    for
      opts <- freshOpts(List(throwing))
      _ <- Runtime.create(opts).use { rt =>
        for
          first <- rt
            .invoke(throwing, KeyArgs("boom", key = "k"), clientReqId = ClientReqId("t1"))
            .attempt
          _ = first match
            case Left(e: CommandRejectedError) =>
              assertEquals(e.errors.map(OperationError.code), List("HANDLER_THREW"))
            case other => fail(s"expected HANDLER_THREW rejection, got $other")
          // Would hang forever if the throwing run leaked the permit.
          _ <- rt
            .invoke(throwing, KeyArgs("ok", key = "k"), clientReqId = ClientReqId("t2"))
            .timeout(10.seconds)
          db <- rt.state
        yield assertEquals(db.getOrElse(memberName, Map.empty).size, 1)
      }
    yield ()
  }

  // serializationKeyFromJson — the by-name path holds JSON args and must learn
  // the key BEFORE decoding and dispatching.

  private final class PlainHandler(handlerSpec: CommandSpec[Any, Unit, KeyArgs, Unit])
      extends CommandHandler[Any, Unit, Any, KeyArgs, Unit](handlerSpec):
    def handle(args: KeyArgs, proof: Unit, ports: Any)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      Right(List(createDraft(args.name)))

  private val derivedKeySpec: CommandSpec[Any, Unit, KeyArgs, Unit] =
    new CommandSpec[Any, Unit, KeyArgs, Unit]:
      override val name: CommandName = CommandName("derived")
      def access: AccessRule[Any, Unit, KeyArgs, Unit] = AccessRule.public[Any, KeyArgs]
      def validate(args: KeyArgs, db: TypedDb[Any], clock: Clock) = Nil
      def optimisticHint(args: KeyArgs, db: TypedDb[Any]) = Nil
      override def serializationKey(args: KeyArgs): Option[String] = Some(s"cart:${args.key}")

  /** A spec that keeps the `CommandSpec` default: no keyed exclusion at all. */
  private val unkeyedSpec: CommandSpec[Any, Unit, KeyArgs, Unit] =
    new CommandSpec[Any, Unit, KeyArgs, Unit]:
      override val name: CommandName = CommandName("unkeyed")
      def access: AccessRule[Any, Unit, KeyArgs, Unit] = AccessRule.public[Any, KeyArgs]
      def validate(args: KeyArgs, db: TypedDb[Any], clock: Clock) = Nil
      def optimisticHint(args: KeyArgs, db: TypedDb[Any]) = Nil

  private val keyedHandler = new PlainHandler(keyedSpec("from-json"))

  private def keyArgsJson(name: String, key: Json): Json =
    Json.obj("name" -> Json.fromString(name), "key" -> key)

  test("serializationKeyFromJson returns the key the spec derives from the decoded args") {
    val args = keyArgsJson("ana", Json.fromString("cart:42"))
    assertEquals(keyedHandler.serializationKeyFromJson(args), Some("cart:42"))
    assertEquals(
      new PlainHandler(derivedKeySpec).serializationKeyFromJson(args),
      Some("cart:cart:42")
    )
  }

  test("serializationKeyFromJson yields None for a spec that declares no key") {
    val args = keyArgsJson("ana", Json.fromString("cart:42"))
    assertEquals(new PlainHandler(unkeyedSpec).serializationKeyFromJson(args), None)
  }

  test("serializationKeyFromJson yields None when a required field is missing") {
    // Undecodable args are rejected with INVALID_ARGS downstream, so the invocation needs no
    // serialization — unkeyed is the intended answer here, not a throw.
    assertEquals(
      keyedHandler.serializationKeyFromJson(Json.obj("name" -> Json.fromString("ana"))),
      None
    )
  }

  test("serializationKeyFromJson yields None when a field has the wrong JSON type") {
    assertEquals(keyedHandler.serializationKeyFromJson(keyArgsJson("ana", Json.fromInt(42))), None)
  }

  test("serializationKeyFromJson yields None for a null key and for a null payload") {
    assertEquals(keyedHandler.serializationKeyFromJson(keyArgsJson("ana", Json.Null)), None)
    assertEquals(keyedHandler.serializationKeyFromJson(Json.Null), None)
  }

  test("serializationKeyFromJson yields None for an empty object and for non-object payloads") {
    assertEquals(keyedHandler.serializationKeyFromJson(Json.obj()), None)
    assertEquals(keyedHandler.serializationKeyFromJson(Json.fromString("cart:42")), None)
    assertEquals(keyedHandler.serializationKeyFromJson(Json.arr(Json.fromString("cart:42"))), None)
  }

  test("serializationKeyFromJson ignores unknown fields, exactly as the args decoder does") {
    val extra = keyArgsJson("ana", Json.fromString("cart:42"))
      .deepMerge(Json.obj("unexpected" -> Json.True))
    assertEquals(keyedHandler.serializationKeyFromJson(extra), Some("cart:42"))
  }

  test("serializationKeyFromJson keeps an empty-string key: only the spec decides") {
    assertEquals(
      keyedHandler.serializationKeyFromJson(keyArgsJson("ana", Json.fromString(""))),
      Some("")
    )
  }
