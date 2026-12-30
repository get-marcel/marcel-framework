package marcel.test

import marcel.async.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.forms.*
import marcel.handlers.LiveQueryFault
import marcel.i18n.TestMessages
import marcel.policy.*
import marcel.read.*
import marcel.rules.*
import marcel.write.*

import io.circe.Decoder
import munit.FunSuite

import java.time.Instant

class AppCodeFailureSpec extends FunSuite:

  case class Sheet(id: RefTo[Sheet], createdAt: Instant, updatedAt: Instant, title: String)
      extends Entity[Sheet] derives MarcelCodec, MarcelEntity

  private val entityDef = summon[EntityDef[Sheet]]
  private val defs = Map[EntityName, EntityDef[?]](entityDef.name -> entityDef)
  private val sheet = Sheet(RefTo[Sheet]("s1"), Instant.EPOCH, Instant.EPOCH, "one")
  private val row: EntityInstance = encodeAsMap(sheet)
  private val db = TypedDb.detached(Map(entityDef.name -> Map(sheet.id.toRef -> row)))
  private val created = Event.EntityCreated(
    EventEnvelope(EventId("1"), Instant.EPOCH, TxnId("txn")),
    entityDef.name,
    sheet.id.toRef,
    row,
    Version(1)
  )

  private val brokenDecoder: EntityDef[Sheet] = new EntityDef[Sheet](
    name = entityDef.name,
    fields = entityDef.fields
  )(using Decoder.instance(_ => endless), entityDef.encoder)

  private def recurses: Boolean = EndlessRecursion.depth(0) < 0
  private def endless[A]: A = identity(endless[A])

  test("an error that stops the process becomes a failure that keeps its stack"):
    val failure = intercept[AppCodeFailure](AppCodeFailure.contained(recurses))
    assertEquals(failure.getMessage, "java.lang.StackOverflowError")
    assertEquals(failure.getStackTrace.head.getMethodName, "depth")

  test("a failed initializer names its cause"):
    val failure = intercept[AppCodeFailure](AppCodeFailure.contained(BrokenInitializer.title))
    assert(failure.getMessage.contains("caused by java.util.NoSuchElementException"), failure)

  test("a caught error is a value"):
    val refusal = new IllegalStateException("no")
    assertEquals(AppCodeFailure.caught(3), Right(3))
    assertEquals(AppCodeFailure.caught(throw refusal), Left(refusal))
    assert(AppCodeFailure.caught(recurses).left.exists(_.isInstanceOf[AppCodeFailure]))

  test("a result and any other error pass unchanged"):
    val refusal = new IllegalStateException("no")
    assertEquals(AppCodeFailure.contained(3), 3)
    assertEquals(intercept[IllegalStateException](AppCodeFailure.contained(throw refusal)), refusal)

  test("endless recursion in an access rule fails each way to evaluate it"):
    val rule = AccessRule.when[Any, Unit, Unit]((_, _) => recurses)
    val context = AccessCtx(None, db, ())
    val _ = intercept[AppCodeFailure](rule.prove((), context))
    val _ = intercept[AppCodeFailure](rule.authorize((), context))
    val _ = intercept[AppCodeFailure](rule.allows((), context))

  test("endless recursion in a read rule or its auth context fails the read"):
    val brokenRule = new ReadPolicy[Any]:
      type AuthContext = Unit
      def buildAuthContext(actor: Option[User])(using db: TypedDb[Any]): Unit = ()
      def rules = ReadRules.unsafePartial(
        ReadRuleEntry.of(ReadPredicate.auth[Any, Unit, Sheet]((_, _) => recurses))
      )
    val brokenContext = new ReadPolicy[Any]:
      type AuthContext = Boolean
      def buildAuthContext(actor: Option[User])(using db: TypedDb[Any]): Boolean = recurses
      def rules = ReadRules.unsafeAllowAll[Any, Boolean]
    val _ = intercept[AppCodeFailure](brokenRule.visibleDb(None, db, defs))
    val _ = intercept[AppCodeFailure](brokenContext.visibleDb(None, db, defs))
    val _ = intercept[AppCodeFailure](brokenContext.buildAuthContextFor(None, db))

  test("endless recursion in the rule list or an invalidation fails the read"):
    def policyOf(readRules: => ReadRules[Any, Unit]): ReadPolicy.Aux[Any, Unit] =
      new ReadPolicy[Any]:
        type AuthContext = Unit
        def buildAuthContext(actor: Option[User])(using db: TypedDb[Any]): Unit = ()
        def rules = readRules
    val unlisted = policyOf(endless)
    val invalidated = policyOf(
      ReadRules.unsafePartial(
        ReadRuleEntry.of(
          ReadRule.public[Any, Unit, Sheet].invalidatedBy[Sheet](_ => endless)
        )
      )
    )
    val commit =
      Commit(List(created), db.rawDb, db.rawDb, EventId("0"), created.envelope.id)
    val _ = intercept[AppCodeFailure](unlisted.visibleDb(None, db, defs))
    val _ = intercept[AppCodeFailure](invalidated.patchForCommit(None, commit, defs))

  test("endless recursion in a row's decoder fails the rule that reads the row"):
    val context = AccessCtx(None, db, ())
    val readRule = ReadRuleEntry.of(ReadRule.public[Any, Unit, Sheet])(using brokenDecoder)
    val writeRule = WriteRule.public[Sheet](using brokenDecoder)
    val _ = intercept[AppCodeFailure](readRule.allowsJson(row, context))
    val _ = intercept[AppCodeFailure](writeRule.authorizeJson(WriteVerb.Create, row, context))

  test("endless recursion in a row's decoder is a decode failure of the row"):
    assertEquals(
      encodedInstance(brokenDecoder, row).left.map(_.toString),
      Left("DecodingFailure at : java.lang.StackOverflowError")
    )

  test("endless recursion in an entity's validator fails the write"):
    val validated = new EntityDef[Sheet](
      name = entityDef.name,
      fields = entityDef.fields,
      frameworkFields = entityDef.frameworkFields,
      validator = MarcelValidator[Sheet](_ => endless)
    )(using entityDef.decoder, entityDef.encoder)
    val valid = Event.EntityCreated(
      EventEnvelope(EventId("1"), Instant.parse("2026-01-01T00:00:00Z"), TxnId("txn")),
      entityDef.name,
      sheet.id.toRef,
      row.filter((field, _) => field == "title"),
      Version(1)
    )
    val _ = intercept[AppCodeFailure](
      WriteValidation.validateAll(
        Map(validated.name -> validated),
        InvariantSet.empty,
        WriteConstraintSet.empty,
        TypedDb.detached(Map.empty),
        List(valid),
        WriteRowGate.system
      )
    )

  test("endless recursion in an invariant or its grouping key rejects the write"):
    List(
      Invariant.row[Sheet](app.Copy.boom)((_, _) => recurses),
      Invariant.count[Sheet](sheet => if recurses then "" else sheet.title).atMost(1)
    ).foreach { invariant =>
      val checked = Invariants.validate(
        Invariants.unsafe(invariant),
        defs,
        TypedDb.detached(Map.empty),
        List(created)
      )
      assertEquals(checked.left.map(OperationError.code), Left("INVARIANT_THREW"))
    }

  test("endless recursion in a write constraint rejects the write"):
    val constraint = WriteConstraint.on[Sheet]("recursive", "IGNORED")(_ =>
      WriteConstraint.rejectWhen(recurses)(TestMessages.text("no"))
    )
    val checked = WriteConstraints.validate(
      WriteConstraintSet(constraint),
      defs,
      TypedDb.detached(Map.empty),
      List(created)
    )
    assertEquals(checked.left.map(_.map(OperationError.code)), Left(List("WRITE_CONSTRAINT_THREW")))

  test("endless recursion in a temporal rule fails its scheduling"):
    val group = TemporalRule
      .at[Sheet](_.createdAt, "recursive")
      .onlyWhile(_ => recurses)
      .withSystemWriteScope(AsyncWriteScope.none)
      .ifAlreadyPast(AlreadyPast.FireNow)
      .emit(_ => Nil)
    val _ = intercept[AppCodeFailure](group.rules.head.desiredRunAt(sheet.id.toRef, row))

  test("endless recursion in a live query is that query's handler error"):
    LiveQueryFault.caught(recurses) match
      case Left(LiveQueryFault.HandlerError(_: AppCodeFailure)) => ()
      case other => fail(s"expected a handler error, got $other")

// Only a top-level object fails in its static initializer.
private object BrokenInitializer:
  val title: String = List.empty[String].head
