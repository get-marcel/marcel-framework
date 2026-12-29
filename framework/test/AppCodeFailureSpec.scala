package marcel.test

import marcel.async.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.handlers.LiveQueryFault
import marcel.i18n.TestMessages
import marcel.policy.*
import marcel.read.*
import marcel.rules.*

import munit.FunSuite

import java.time.Instant

/** Each place that calls app code turns an error that would stop the process into a failed run. */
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

  private def recurses: Boolean = EndlessRecursion.depth(0) < 0

  test("an error that stops the process becomes a failure that keeps its stack"):
    val failure = intercept[AppCodeFailure](AppCodeFailure.contained(recurses))
    assertEquals(failure.getMessage, "java.lang.StackOverflowError")
    assertEquals(failure.getStackTrace.head.getMethodName, "depth")

  test("a failed initializer names its cause"):
    val failure = intercept[AppCodeFailure](AppCodeFailure.contained(BrokenInitializer.title))
    assert(failure.getMessage.contains("caused by java.util.NoSuchElementException"), failure)

  test("a result and any other error pass unchanged"):
    val refusal = new IllegalStateException("no")
    assertEquals(AppCodeFailure.contained(3), 3)
    assertEquals(intercept[IllegalStateException](AppCodeFailure.contained(throw refusal)), refusal)

  test("an access rule"):
    val rule = AccessRule.when[Any, Unit, Unit]((_, _) => recurses)
    val context = AccessCtx(None, db, ())
    val _ = intercept[AppCodeFailure](rule.prove((), context))
    val _ = intercept[AppCodeFailure](rule.authorize((), context))
    val _ = intercept[AppCodeFailure](rule.allows((), context))

  test("a read rule and the context it reads"):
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

  test("an invariant and the key it groups by"):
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

  test("a write constraint"):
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

  test("a temporal rule"):
    val group = TemporalRule
      .at[Sheet](_.createdAt, "recursive")
      .onlyWhile(_ => recurses)
      .withSystemWriteScope(AsyncWriteScope.none)
      .ifAlreadyPast(AlreadyPast.FireNow)
      .emit(_ => Nil)
    val _ = intercept[AppCodeFailure](group.rules.head.desiredRunAt(sheet.id.toRef, row))

  test("a live query"):
    LiveQueryFault.caught(recurses) match
      case Left(LiveQueryFault.HandlerError(_: AppCodeFailure)) => ()
      case other => fail(s"expected a handler error, got $other")

// Only a top-level object fails in its static initializer.
private object BrokenInitializer:
  val title: String = List.empty[String].head
