package marcel.test

import java.time.Instant

import io.circe.Json
import marcel.core.*
import marcel.entity.*
import org.scalacheck.Gen
import marcel.i18n.TestMessages

/** Reusable ScalaCheck generators for framework property-based tests.
  *
  * Extracted from CodecsSpec so other Phase 3 properties (replay determinism, optimisticHint
  * convergence, recovery) share the same shape. Numeric ranges are bounded so generated values
  * round-trip cleanly through the JSON codec — `Json.fromDoubleOrNull` only preserves doubles that
  * are exactly representable, so we go through `Json.fromLong` for numbers.
  *
  * JVM-only for now. When Phase 3 adds JVM/JS codec parity property, lift this into `shared/test/`
  * and add scalacheck cross-build to the test deps.
  */
object Generators:

  /** Short alphanumeric, never empty. Used wherever a non-empty identifier is needed. */
  val nonEmptyStr: Gen[String] = Gen.alphaNumStr.suchThat(_.nonEmpty).map(_.take(20))

  /** Json values bounded in depth so the property doesn't explode on a single iteration. */
  def jsonGen(depth: Int): Gen[Json] =
    if depth <= 0 then leafJson
    else
      Gen.frequency(
        4 -> leafJson,
        1 -> Gen
          .listOfN(2, Gen.zip(nonEmptyStr, jsonGen(depth - 1)))
          .map(kvs => Json.fromFields(kvs))
      )

  private val leafJson: Gen[Json] = Gen.oneOf(
    nonEmptyStr.map(Json.fromString),
    Gen.choose(-1000L, 1000L).map(Json.fromLong),
    Gen.const(Json.True),
    Gen.const(Json.False),
    Gen.const(Json.Null)
  )

  val dataMapGen: Gen[Map[String, Json]] =
    Gen.choose(0, 3).flatMap { n =>
      Gen.listOfN(n, Gen.zip(nonEmptyStr, jsonGen(2))).map(_.toMap)
    }

  val envelopeGen: Gen[EventEnvelope] =
    for
      id <- Gen.uuid.map(_.toString).map(EventId(_))
      t <- Gen.choose(0L, Long.MaxValue / 4)
      txn <- Gen.uuid.map(_.toString).map(TxnId(_))
      causation <- Gen.option(Gen.uuid.map(_.toString).map(CausationId(_)))
    yield EventEnvelope(id, Instant.ofEpochMilli(t), txn, causation)

  val versionGen: Gen[Version] = Gen.choose(1, 5).map(Version(_))

  val commandErrorGen: Gen[OperationError] = Gen.oneOf(
    for
      f <- nonEmptyStr
      c <- nonEmptyStr
      m <- nonEmptyStr
    yield (OperationError.Field(f, c, TestMessages.text(m)): OperationError),
    for
      c <- nonEmptyStr
      m <- nonEmptyStr
    yield (OperationError.Form(c, TestMessages.text(m)): OperationError),
    for
      e <- nonEmptyStr.map(EntityName(_))
      r <- nonEmptyStr.map(Ref(_))
      c <- nonEmptyStr
      m <- nonEmptyStr
    yield (OperationError.Reference(e, r, c, TestMessages.text(m)): OperationError),
    for
      c <- nonEmptyStr
      m <- nonEmptyStr
    yield (OperationError.Permission(c, TestMessages.text(m)): OperationError),
    for
      f <- Gen.option(nonEmptyStr)
      c <- nonEmptyStr
      m <- nonEmptyStr
    yield (OperationError.Conflict(f, c, TestMessages.text(m)): OperationError)
  )

  val eventGen: Gen[Event] = Gen.oneOf(
    for
      eventEnvelope <- envelopeGen
      entity <- nonEmptyStr.map(EntityName(_))
      ref <- nonEmptyStr.map(Ref(_))
      data <- dataMapGen
      v <- versionGen
    yield (Event.EntityCreated(eventEnvelope, entity, ref, data, v): Event),
    for
      eventEnvelope <- envelopeGen
      entity <- nonEmptyStr.map(EntityName(_))
      ref <- nonEmptyStr.map(Ref(_))
      data <- dataMapGen
      v <- versionGen
    yield (Event.FieldUpdated(eventEnvelope, entity, ref, data, v): Event),
    for
      eventEnvelope <- envelopeGen
      entity <- nonEmptyStr.map(EntityName(_))
      ref <- nonEmptyStr.map(Ref(_))
      v <- versionGen
    yield (Event.EntityDeleted(eventEnvelope, entity, ref, v): Event),
    for
      eventEnvelope <- envelopeGen
      name <- nonEmptyStr.map(CommandName(_))
      args <- dataMapGen
      actor <- Gen.option(nonEmptyStr.map(RefTo[User](_)))
      cri <- nonEmptyStr.map(ClientReqId(_))
    yield (Event.CommandInvoked(eventEnvelope, name, args, actor, cri): Event),
    for
      eventEnvelope <- envelopeGen
      name <- nonEmptyStr.map(CommandName(_))
      args <- dataMapGen
      actor <- Gen.option(nonEmptyStr.map(RefTo[User](_)))
      n <- Gen.choose(1, 3)
      errs <- Gen.listOfN(n, commandErrorGen)
      cri <- nonEmptyStr.map(ClientReqId(_))
    yield (Event.CommandRejected(eventEnvelope, name, args, actor, errs, cri): Event)
  )

  /** A coherent stream of events for replay tests: bounded length, no duplicate UUIDs. */
  val eventStreamGen: Gen[List[Event]] =
    Gen.choose(0, 12).flatMap(n => Gen.listOfN(n, eventGen))
