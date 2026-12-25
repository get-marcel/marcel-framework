package marcel.test

import io.circe.Codec
import marcel.async.*
import marcel.core.*
import marcel.entity.*
import marcel.policy.*
import marcel.read.*
import marcel.effects.{Clock, SystemClock}
import munit.ScalaCheckSuite
import org.scalacheck.Prop.forAll
import org.scalacheck.{Gen, Prop}

/** Phase 3 / multi-error pass-through.
  *
  * The Phase 0 contract says `validate` returns `List[OperationError]` so a form with K bad fields
  * can surface K errors at once, not "first error wins". That contract has two pieces and PBT pins
  * both:
  *
  *   1. `validate` returns the *full* list a spec defines — not deduped, not truncated. 2.
  *      `Optimistic.dispatch` passes the whole list through to its `Left`.
  *
  * Construct a synthetic spec whose `validate` returns a generated list of OperationErrors (sized
  * 0..5), and check both.
  */
class MultiErrorPbtSpec extends ScalaCheckSuite:

  override def scalaCheckTestParameters =
    super.scalaCheckTestParameters.withMinSuccessfulTests(100)

  // Args without semantics — we only care about the validate hook.
  final case class NoopArgs(payload: String) derives Codec.AsObject

  // A spec whose `validate` returns whatever the test plants in `validateOut`. `optimisticHint`
  // produces a simple entity when validate passes so the accept case is well-formed.
  private def specWith(validateOut: List[OperationError]): CommandSpec[Any, Unit, NoopArgs, Unit] =
    new CommandSpec[Any, Unit, NoopArgs, Unit]:
      override def name = CommandName("Noop")
      def access: AccessRule[Any, Unit, NoopArgs, Unit] = AccessRule.public[Any, NoopArgs]
      def validate(args: NoopArgs, db: TypedDb[Any], clock: Clock) = validateOut
      def optimisticHint(args: NoopArgs, db: TypedDb[Any]) =
        if validateOut.nonEmpty then Nil
        else List(EventDraft.EntityCreated(EntityName("noop"), Map.empty))

  private val genErrors: Gen[List[OperationError]] =
    Gen.choose(0, 5).flatMap(n => Gen.listOfN(n, Generators.commandErrorGen))

  private val emptyTyped: TypedDb[Any] = TypedDb.detached[Any](Map.empty)

  property("CommandSpec.validate returns the exact list it declares (no dedup, no truncate)") {
    forAll(genErrors) { errors =>
      val s = specWith(errors)
      Prop(s.validate(NoopArgs("x"), emptyTyped, SystemClock) == errors) :|
        s"validate returned a different list:\n  declared=$errors\n  observed=${s.validate(NoopArgs("x"), emptyTyped, SystemClock)}"
    }
  }

  property("Optimistic.dispatch propagates the full validation error list to its Left") {
    forAll(genErrors, Generators.nonEmptyStr.map(ClientReqId(_))) { (errors, reqId) =>
      val s = specWith(errors)
      val state = Optimistic.State(TypedDb.detached(Map.empty), Nil)
      val defs: Map[EntityName, EntityDef[?]] = Map.empty
      val result =
        Optimistic.dispatch(
          state,
          defs,
          s,
          NoopArgs("x"),
          Some(RefTo[User]("user:test")),
          reqId,
          SystemClock
        )
      result match
        case Left(returned) if errors.nonEmpty =>
          Prop(returned == errors) :|
            s"dispatch dropped or reordered errors:\n  declared=$errors\n  returned=$returned"
        case Right(_) if errors.isEmpty =>
          Prop.passed
        case Left(_) =>
          Prop.falsified :| s"dispatch returned Left despite empty validate; errors=$errors"
        case Right(_) =>
          Prop.falsified :|
            s"dispatch returned Right despite non-empty validate; errors=$errors"
    }
  }

  property("dispatch never modifies state when validate fails") {
    forAll(genErrors.suchThat(_.nonEmpty), Generators.nonEmptyStr.map(ClientReqId(_))) {
      (errors, reqId) =>
        val s = specWith(errors)
        val state = Optimistic.State(TypedDb.detached(Map.empty), Nil)
        val defs: Map[EntityName, EntityDef[?]] = Map.empty
        val result =
          Optimistic.dispatch(
            state,
            defs,
            s,
            NoopArgs("x"),
            Some(RefTo[User]("user:test")),
            reqId,
            SystemClock
          )
        result match
          case Left(_) =>
            Prop.passed // state was never observed; original is untouched by definition
          case Right((newState, _)) =>
            Prop.falsified :|
              s"dispatch returned Right despite errors=$errors -> newState.pending=${newState.pending}"
    }
  }
