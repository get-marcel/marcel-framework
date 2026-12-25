package marcel.boot

import scala.quoted.*

/** Apps extend this to declare the secrets they need. The implementor lists `val openAiKey =
  * Secret(...)` etc., and `all` is derived at compile time via macro: it scans the implementor's
  * `val` members of type `Secret` and emits `List(openAiKey, stripeKey, ...)` in declaration order.
  *
  * ```
  * object AppSecrets extends AppSecretsBase:
  *   val openAiKey = Secret("OPENAI_API_KEY", "OpenAI key (raw)")
  *   val stripeKey = Secret("STRIPE_SECRET_KEY", "Stripe sk_...")
  * ```
  *
  * Wire `AppSecrets.all` into `RuntimeOptions.declaredSecrets`. Handlers read values directly:
  * `AppSecrets.openAiKey.value match { case Right(key) => ...; case Left(err) => IO.pure(Left(err))
  * }`.
  */
trait AppSecretsBase:
  inline def all: List[Secret] = ${ AppSecretsMacro.allImpl('this) }

private object AppSecretsMacro:

  def allImpl(self: Expr[AppSecretsBase])(using Quotes): Expr[List[Secret]] =
    import quotes.reflect.*
    val term = self.asTerm
    val secretTpe = TypeRepr.of[Secret]

    // For `object Foo extends AppSecretsBase`, `this` at the call site has the singleton
    // type `Foo.type`. `classSymbol` on that gives the module class which carries the `val`
    // members.
    val sym = term.tpe.classSymbol.getOrElse(
      report.errorAndAbort(
        s"AppSecretsBase.all: cannot resolve class for ${term.tpe.show}. " +
          "Extend AppSecretsBase from a concrete `object` (not a trait or abstract class)."
      )
    )

    val secretFields = sym.fieldMembers.filter { f =>
      f.tree match
        case v: ValDef => v.tpt.tpe =:= secretTpe
        case _ => false
    }

    // `fieldMembers` does not preserve source order — sort by the position of each ValDef so
    // `all` reflects the declaration order in the implementor.
    val ordered = secretFields.sortBy(_.pos.map(_.start).getOrElse(0))

    val refs = ordered.map { f =>
      Select(term, f).asExprOf[Secret]
    }

    Expr.ofList(refs)
