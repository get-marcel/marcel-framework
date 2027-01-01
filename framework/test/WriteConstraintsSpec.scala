package marcel.test

import io.circe.Json
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.jobs.*
import marcel.policy.*
import marcel.read.*
import marcel.rules.*
import marcel.write.*
import munit.FunSuite

import java.time.Instant
import marcel.i18n.{Message, Messages, TestMessages}

class WriteConstraintsSpec extends FunSuite:

  case class Account(
      id: RefTo[Account],
      createdAt: Instant,
      updatedAt: Instant,
      balance: Long
  ) extends Entity[Account] derives MarcelCodec, MarcelEntity

  private val accountDef = summon[EntityDef[Account]]
  private val defs = Map(accountDef.name -> accountDef)

  private def create(balance: Long, at: Long = 1234L): Event =
    Event.EntityCreated(
      EventEnvelope(EventId(s"event-$balance"), Instant.ofEpochMilli(at), TxnId("txn")),
      accountDef.name,
      Ref(s"account-$balance"),
      Map("balance" -> Json.fromLong(balance)),
      Version(1)
    )

  private def nonNegative(seen: collection.mutable.ListBuffer[Instant]) =
    WriteConstraint.on[Account](
      ruleId = "account-balance-non-negative",
      code = "NEGATIVE_BALANCE",
      verbs = Set(MutationVerb.Create, MutationVerb.Update),
      fields = Set("balance")
    ) { context =>
      seen += context.instant
      WriteConstraint.rejectWhen(context.after.view[Account].all.exists(_.balance < 0))(
        TestMessages.text("balance must not be negative")
      )
    }

  test("writer chokepoint rejects a constraint using the candidate post-state and batch instant"):
    val seen = collection.mutable.ListBuffer.empty[Instant]
    val result = WriteValidation.validateAll(
      defs,
      InvariantSet.empty,
      WriteConstraintSet(nonNegative(seen)),
      TypedDb.detached(Map.empty),
      List(create(-1L)),
      WriteRowGate.system
    )

    assertEquals(
      result.left.toOption.toList.flatten.map(OperationError.code),
      List("NEGATIVE_BALANCE")
    )
    assertEquals(seen.toList, List(Instant.ofEpochMilli(1234L)))

  test("constraint is skipped when its target mutation is absent"):
    var evaluated = false
    val constraint = WriteConstraint.on[Account](
      ruleId = "updates-only",
      code = "UPDATES_ONLY",
      verbs = Set(MutationVerb.Update)
    ) { _ =>
      evaluated = true
      WriteConstraint.reject(TestMessages.text("must not run"))
    }

    assertEquals(
      WriteConstraints.validate(
        WriteConstraintSet(constraint),
        defs,
        TypedDb.detached(Map.empty),
        List(create(1L))
      ),
      Right(())
    )
    assert(!evaluated)

  test("throwing constraint becomes a deterministic write rejection"):
    val constraint = WriteConstraint.on[Account]("broken-rule", "IGNORED") { _ =>
      throw new IllegalStateException("boom")
    }

    val result = WriteConstraints.validate(
      WriteConstraintSet(constraint),
      defs,
      TypedDb.detached(Map.empty),
      List(create(1L))
    )

    assertEquals(
      result.left.toOption.toList.flatten.map(OperationError.code),
      List("WRITE_CONSTRAINT_THREW")
    )
    // The rule id and the exception stay in `detail`; the sentence is generic and translated.
    FrameworkCatalog.assertRenders(
      OperationError.message(result.left.toOption.toList.flatten.head),
      "A write constraint failed to run.",
      "Uma restrição de escrita falhou ao executar."
    )

  private case class Overdraft(account: Account, limit: Long)

  private val overdraftLimit = WriteConstraint.on[Account](
    ruleId = "overdraft-limit",
    code = "OVERDRAWN"
  ) { context =>
    val overdrafts = context
      .touchedAfter[Account]()
      .map(account => Overdraft(account, limit = 10L))
      .filter(overdraft => overdraft.account.balance < -overdraft.limit)
      .sortBy(_.account.balance)
    WriteConstraint.rejectFirst(overdrafts)(overdraft =>
      Message(
        app.Copy.tableHoldsUpTo,
        "table" -> overdraft.account.id.value,
        "limit" -> overdraft.limit,
        "count" -> -overdraft.account.balance
      )
    )
  }

  private def refusals(balances: Long*): List[(String, String)] =
    WriteConstraints
      .validate(
        WriteConstraintSet(overdraftLimit),
        defs,
        TypedDb.detached(Map.empty),
        balances.toList.map(create(_))
      )
      .left
      .toOption
      .toList
      .flatten
      .map(error => (OperationError.code(error), Messages.source(OperationError.message(error))))

  test("rejectFirst fills the sentence from the violation"):
    assertEquals(
      refusals(-12L),
      List("OVERDRAWN" -> "account--12 seats 10, and this would make 12")
    )

  test("rejectFirst answers several violations with the first in the order given"):
    assertEquals(
      refusals(-12L, -30L, 5L, -20L),
      List("OVERDRAWN" -> "account--30 seats 10, and this would make 30")
    )

  test("rejectFirst accepts the batch when nothing is violated"):
    assertEquals(refusals(-10L, 5L), Nil)

  test("rejectFirst takes an Option as the one possible violation"):
    def refusal(limit: Option[Int]): Option[String] =
      WriteConstraint
        .rejectFirst(limit)(max => Message(app.Copy.atMost, "max" -> max))
        .map(message => Messages.source(message))
    assertEquals(refusal(Some(3)), Some("At most 3"))
    assertEquals(refusal(None), None)

  test("duplicate rule ids fail registration"):
    val seen = collection.mutable.ListBuffer.empty[Instant]
    interceptMessage[IllegalArgumentException](
      "requirement failed: duplicate write constraint rule id(s): account-balance-non-negative"
    ) {
      WriteConstraintSet(nonNegative(seen), nonNegative(seen))
    }

  test("registration rejects unknown and framework-owned system entities"):
    val seen = collection.mutable.ListBuffer.empty[Instant]
    val accountConstraint = nonNegative(seen)
    val systemConstraint = WriteConstraint.on[TrackedJob](
      ruleId = "job-status",
      code = "JOB_STATUS"
    )(_ => WriteConstraint.accept)
    val trackedJobDef = summon[EntityDef[TrackedJob]]

    assertEquals(
      WriteConstraints.registrationErrors(WriteConstraintSet(accountConstraint), Map.empty),
      List("write constraint 'account-balance-non-negative' targets unknown entity 'account'")
    )
    assertEquals(
      WriteConstraints.registrationErrors(
        WriteConstraintSet(systemConstraint),
        Map(trackedJobDef.name -> trackedJobDef)
      ),
      List("write constraint 'job-status' targets system entity 'trackedJob'")
    )

  // WriteConstraintContext.touchedRefs — how a constraint narrows a candidate
  // batch to "the rows I care about". Over-selecting costs work; under-selecting
  // lets a mutation through unchecked, so each filter gets its own test.

  private def contextOf(events: List[Event]): WriteConstraintContext =
    WriteConstraintContext(
      before = TypedDb.detached[Any](Map.empty),
      after = TypedDb.detached[Any](Map.empty),
      events = events,
      instant = Instant.ofEpochMilli(0L)
    )

  private def updateEvent(ref: String, data: Map[String, Json]): Event =
    Event.FieldUpdated(
      EventEnvelope(EventId(s"update-$ref"), Instant.ofEpochMilli(1L), TxnId("txn")),
      accountDef.name,
      Ref(ref),
      data,
      Version(1),
      None
    )

  private def deleteEvent(ref: String): Event =
    Event.EntityDeleted(
      EventEnvelope(EventId(s"delete-$ref"), Instant.ofEpochMilli(1L), TxnId("txn")),
      accountDef.name,
      Ref(ref),
      Version(1)
    )

  private def createEvent(ref: String): Event =
    Event.EntityCreated(
      EventEnvelope(EventId(s"create-$ref"), Instant.ofEpochMilli(1L), TxnId("txn")),
      accountDef.name,
      Ref(ref),
      Map("balance" -> Json.fromLong(0L)),
      Version(1)
    )

  test("touchedRefs defaults to every mutation verb"):
    val context =
      contextOf(List(createEvent("a1"), updateEvent("a2", Map.empty), deleteEvent("a3")))
    assertEquals(
      context.touchedRefs[Account]().map(_.value),
      Set("a1", "a2", "a3")
    )

  test("touchedRefs restricted to Create sees only creations"):
    val context =
      contextOf(List(createEvent("a1"), updateEvent("a2", Map.empty), deleteEvent("a3")))
    assertEquals(
      context.touchedRefs[Account](verbs = Set(MutationVerb.Create)).map(_.value),
      Set("a1")
    )

  test("touchedRefs restricted to Delete sees only deletions"):
    val context = contextOf(List(createEvent("a1"), deleteEvent("a3")))
    assertEquals(
      context.touchedRefs[Account](verbs = Set(MutationVerb.Delete)).map(_.value),
      Set("a3")
    )

  test("an empty verb set selects nothing at all"):
    val context = contextOf(List(createEvent("a1"), deleteEvent("a3")))
    assertEquals(context.touchedRefs[Account](verbs = Set.empty), Set.empty[RefTo[Account]])

  test("the field filter narrows updates to the ones touching a named field"):
    val context = contextOf(
      List(
        updateEvent("a1", Map("balance" -> Json.fromLong(5L))),
        updateEvent("a2", Map("label" -> Json.fromString("x")))
      )
    )
    assertEquals(
      context.touchedRefs[Account](fields = Set("balance")).map(_.value),
      Set("a1")
    )

  test("the field filter matches when ANY named field is present in the patch"):
    val context = contextOf(
      List(updateEvent("a1", Map("label" -> Json.fromString("x"), "balance" -> Json.fromLong(5L))))
    )
    assertEquals(
      context.touchedRefs[Account](fields = Set("balance", "currency")).map(_.value),
      Set("a1")
    )

  test("the field filter is ignored for creations and deletions"):
    // A create writes every field and a delete removes them all — narrowing by field there would
    // silently exempt exactly the mutations a constraint most needs to see.
    val context = contextOf(List(createEvent("a1"), deleteEvent("a2")))
    assertEquals(
      context.touchedRefs[Account](fields = Set("balance")).map(_.value),
      Set("a1", "a2")
    )

  test("an empty field set imposes no field restriction on updates"):
    val context = contextOf(List(updateEvent("a1", Map("label" -> Json.fromString("x")))))
    assertEquals(context.touchedRefs[Account]().map(_.value), Set("a1"))

  test("events of another entity are never selected"):
    val otherEntityEvent = Event.EntityCreated(
      EventEnvelope(EventId("other"), Instant.ofEpochMilli(1L), TxnId("txn")),
      EntityName("invoice"),
      Ref("i1"),
      Map.empty,
      Version(1)
    )
    assertEquals(
      contextOf(List(otherEntityEvent)).touchedRefs[Account](),
      Set.empty[RefTo[Account]]
    )

  test("a ref touched by several events in one batch appears once"):
    val context = contextOf(
      List(createEvent("a1"), updateEvent("a1", Map("balance" -> Json.fromLong(7L))))
    )
    assertEquals(context.touchedRefs[Account]().map(_.value), Set("a1"))

  test("an empty batch touches nothing"):
    assertEquals(contextOf(Nil).touchedRefs[Account](), Set.empty[RefTo[Account]])

  test("a non-mutation event in the batch is ignored"):
    val commandEvent = Event.CommandInvoked(
      EventEnvelope(EventId("cmd"), Instant.ofEpochMilli(1L), TxnId("txn")),
      CommandName("Transfer"),
      Map.empty,
      None,
      ClientReqId("req-1")
    )
    assertEquals(
      contextOf(List(commandEvent, createEvent("a1"))).touchedRefs[Account]().map(_.value),
      Set("a1")
    )
