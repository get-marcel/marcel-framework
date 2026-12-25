package marcel.macros

import marcel.core.Effect
import marcel.effects.{EffectRegistry, KnownErrorType}

import scala.quoted.*

/** Implementation of `derives Effect`: aborts on the first port rule a type breaks, naming the
  * rule, the method, the fix and the reason.
  */
object EffectMacro:

  /** Set of fully-qualified type names whose appearance in a method's return type is rejected.
    * Compared by name (not by `<:<`) so the macro can stay cross-platform — referencing
    * `cats.effect.IO` directly here would force the framework to depend on cats-effect from the
    * `shared/` module.
    */
  private val asyncTypeFqns: Set[String] = Set(
    "scala.concurrent.Future",
    "cats.effect.IO",
    "cats.effect.kernel.Async",
    "cats.effect.kernel.Sync",
    "monix.eval.Task",
    "zio.ZIO",
    "zio.Task",
    "zio.IO",
    "zio.UIO",
    "zio.URIO",
    "zio.RIO",
    "java.util.concurrent.CompletableFuture",
    "java.util.concurrent.CompletionStage",
    "java.util.concurrent.Future",
    "fs2.Stream",
    "akka.stream.scaladsl.Source",
    "org.apache.pekko.stream.scaladsl.Source"
  )

  def deriveImpl[T: Type](using q: Quotes): Expr[Effect[T]] =
    import q.reflect.*

    // `derives Effect` on `object Foo` passes `Foo.type`; widen it to the underlying class so
    // `classSymbol`/`declaredMethods` work the same as for `class FooLive` and `trait Foo`.
    val tpe = TypeRepr.of[T].widen
    val sym = tpe.classSymbol.getOrElse {
      report.errorAndAbort(
        s"derives Effect: cannot resolve a class symbol from ${tpe.show}. " +
          "Effect can be derived on a class, trait, or object."
      )
    }
    val displayName = sym.name.stripSuffix("$")

    // Filter out compiler-generated methods so the rules only fire on user-declared ones.
    val methods = sym.declaredMethods.filterNot { m =>
      m.flags.is(Flags.Synthetic) ||
      m.flags.is(Flags.Artifact) ||
      m.name == "<init>" ||
      m.name.contains("$default$")
    }

    checkRule5NoVar(displayName, sym)
    checkRule7SuffixWellFormed(displayName, methods)
    checkRule1BangNotFinal(displayName, methods)
    checkRule2PureIsFinal(displayName, methods)
    checkRule3NoAsyncReturn(displayName, methods)
    checkRule4PublicBangExists(displayName, methods)
    // Rule 8 enforces rule 6: a macro cannot read same-unit method bodies.
    checkRule8EffectDiscipline(displayName, methods)
    checkRule9PortFailureTree(displayName, methods)
    checkRule10ConvergentFence(displayName, methods)

    '{ new Effect[T] {} }

  /** Implementation of `EffectRegistry.derived` — structural port validation over an effects
    * registry case class. Walks the case fields and runs the signature-level port rules against
    * each field's DECLARED type (the port trait). Non-case-class registries (`Unit` in tests and
    * effect-less apps) pass silently, mirroring `EffectRewire.noop`.
    *
    * Two deltas vs `deriveImpl`:
    *   - Rules 3 and 8 are re-implemented TYPE-based (`memberType`) instead of tree-based: on the
    *     app side the port traits come from the framework JAR, where `Symbol.tree` is not
    *     available.
    *   - Rule 2 skips `Deferred` members: an abstract non-`_!` member on a port trait is its
    *     configuration surface (`def defaultFrom: Email`) — `EffectRewire` delegates these — not a
    *     pure helper that needs `final`.
    */
  def registryImpl[Ports: Type](using q: Quotes): Expr[EffectRegistry[Ports]] =
    import q.reflect.*
    val tpe = TypeRepr.of[Ports].dealias
    val sym = tpe.typeSymbol

    // Registry wrappers reconstruct the concrete type through its primary constructor. Generic
    // applied registries are rejected rather than structurally validated but silently left
    // unwrapped by EffectRewire/EffectOperationGuard.
    val isPlainCaseClass =
      sym.isClassDef && sym.flags.is(Flags.Case) && (tpe match
        case AppliedType(_, _) => false
        case _ => true)

    if tpe =:= TypeRepr.of[Unit] then ()
    else if !isPlainCaseClass then
      report.errorAndAbort(
        s"""EffectRegistry derivation error for ${tpe.show}:
           |  An app ports registry must be a non-generic case class with one field per registered
           |  port, or Unit when the app has no ports. Other registry shapes cannot be
           |  structurally validated and reconstructed with wrappers, so accepting one would
           |  silently remove Marcel's port-boundary guarantees.
           |
           |  Fix: declare `case class Ports(<port>: <PortTrait>, ...)` and use that concrete
           |  case class as MarcelApp's ports type.
           |""".stripMargin
      )
    else
      sym.caseFields.foreach { f =>
        val ft = tpe.memberType(f).widenTermRefByName.dealias
        val portSym = ft.typeSymbol
        val displayName = s"${sym.name}.${f.name} (port ${portSym.name})"
        // Full EFFECTIVE surface, not just leaf declarations: a base trait can carry an unsafe
        // `_!` (no capability, async return) that the leaf inherits — handlers reach it through
        // `ports.<port>` all the same. Universal bases (Any/AnyRef/Object/Matchable) are excluded:
        // their members (toString, equals, ...) are not port surface.
        val universalOwners =
          Set("scala.Any", "scala.AnyRef", "java.lang.Object", "scala.Matchable")
        val methods = portSym.methodMembers.filterNot { m =>
          m.flags.is(Flags.Synthetic) ||
          m.flags.is(Flags.Artifact) ||
          m.isClassConstructor ||
          m.name == "<init>" ||
          m.name == "$init$" ||
          m.name.contains("$default$") ||
          universalOwners.contains(m.owner.fullName)
        }
        checkRule5NoVar(displayName, portSym)
        checkRule7SuffixWellFormed(displayName, methods)
        checkRule1BangNotFinal(displayName, methods)
        checkRule2PureIsFinal(displayName, methods.filterNot(_.flags.is(Flags.Deferred)))
        checkRule3NoAsyncReturnTyped(displayName, ft, methods)
        checkRule4RegistryFieldIsPort(sym.name, f.name, ft, methods)
        checkRule8EffectDisciplineTyped(displayName, ft, methods)
        checkRule9PortFailureTyped(displayName, ft, methods)
        checkRule10ConvergentFenceTyped(displayName, ft, methods)
      }

    '{ new EffectRegistry[Ports] {} }

  // `_!` methods must remain overridable so the framework can intercept effects.

  private def checkRule1BangNotFinal(using
      q: Quotes
  )(
      displayName: String,
      methods: List[q.reflect.Symbol]
  ): Unit =
    import q.reflect.*
    methods.foreach { m =>
      if m.name.endsWith("_!") && m.flags.is(Flags.Final) then
        report.errorAndAbort(
          s"""Effect rule 1 violation in $displayName.${m.name}:
             |  Method ends in `_!` (marks an IO/effect call) but is `final`.
             |
             |  IO methods must remain overridable so test fakes can substitute the effect:
             |
             |      object FakeFoo extends ${displayName}:
             |        override def ${m.name}(...) = Right(cannedValue)
             |
             |  Why: faking is the substitution point for tests. A `final _!` closes that door,
             |  leaving the handler untestable without hitting the real network/disk/clock.
             |
             |  Fix: remove `final` from `${m.name}`.
             |""".stripMargin
        )
    }

  // Methods without `_!` must be final so an override cannot smuggle in an effect.

  private def checkRule2PureIsFinal(using
      q: Quotes
  )(
      displayName: String,
      methods: List[q.reflect.Symbol]
  ): Unit =
    import q.reflect.*
    methods.foreach { m =>
      if !m.name.endsWith("_!") && !m.flags.is(Flags.Final) then
        report.errorAndAbort(
          s"""Effect rule 2 violation in $displayName.${m.name}:
             |  Method does NOT end in `_!` (so by convention it is pure) but is not `final`.
             |
             |  Pure helpers inside an Effect must be `final`. Fakes inherit them untouched and
             |  can only override `_!` methods. A non-final pure method invites silent fakes that
             |  override pure logic too, defeating the test discipline (and making bugs in the
             |  pure layer invisible because tests run against the fake's override, not the
             |  real one).
             |
             |  Fix one of:
             |    (a) Add `final` if `${m.name}` is genuinely pure (no IO, no calls to `_!`
             |        methods).
             |    (b) Rename to `${m.name}_!` if `${m.name}` actually performs IO. Then it
             |        becomes part of the effect surface, overridable in fakes by design.
             |""".stripMargin
        )
    }

  // Return types cannot contain async wrappers; handlers are synchronous by contract.

  private def checkRule3NoAsyncReturn(using
      q: Quotes
  )(
      displayName: String,
      methods: List[q.reflect.Symbol]
  ): Unit =
    import q.reflect.*

    def isAsyncSym(s: Symbol): Boolean =
      s != Symbol.noSymbol && asyncTypeFqns.contains(s.fullName)

    def containsAsync(t: TypeRepr): Boolean =
      isAsyncSym(t.typeSymbol) || (t.dealias match
        case AppliedType(ctor, args) =>
          isAsyncSym(ctor.typeSymbol) || args.exists(containsAsync)
        case _ => false)

    methods.foreach { m =>
      m.tree match
        case d: DefDef =>
          val rt = d.returnTpt.tpe
          if containsAsync(rt) then
            report.errorAndAbort(
              s"""Effect rule 3 violation in $displayName.${m.name}:
                 |  Return type contains an async wrapper (Future / IO / Task / ZIO):
                 |      ${rt.show}
                 |
                 |  Ports must return synchronous values. The Marcel runtime invokes ports on
                 |  a virtual-thread blocking pool, so blocking inline (HTTP send, SDK call,
                 |  `Await.result(future, timeout)`) is fine — but propagating an async wrapper
                 |  upward defeats two invariants:
                 |    - replay determinism: the runtime expects an `Either` it can persist
                 |      immediately, not an unevaluated effect.
                 |    - fake substitutability: fakes return concrete values, not effect monads.
                 |
                 |  Fix: if the underlying library returns a `Future`, await it inline with a
                 |  finite timeout:
                 |
                 |      def ${m.name}(...): Either[PortFailure[Err], Out] =
                 |        try
                 |          val result = scala.concurrent.Await.result(libCall, 30.seconds)
                 |          Right(result)
                 |        catch case timeout: java.util.concurrent.TimeoutException =>
                 |          Left(PortFailure.OutcomeUnknown(timeout.toString))
                 |
                 |  Pick a timeout that fits the call's expected latency. Never propagate the
                 |  Future up; handlers and callers see only synchronous values.
                 |""".stripMargin
            )
        case _ => ()
    }

  // An effect port must expose at least one overridable `_!` method.

  private def checkRule4PublicBangExists(using
      q: Quotes
  )(
      displayName: String,
      methods: List[q.reflect.Symbol]
  ): Unit =
    import q.reflect.*

    val bangs = methods.filter(_.name.endsWith("_!"))
    val overridable = bangs.filter { m =>
      !m.flags.is(Flags.Private) && m.privateWithin.isEmpty
    }

    if overridable.isEmpty then
      val msg =
        if bangs.isEmpty then s"""Effect rule 4 violation in $displayName:
             |  No `_!` (IO) method declared.
             |
             |  An Effect must have at least one method that performs IO, marked by the `_!`
             |  suffix. Without one, this isn't an Effect — it's a regular utility object that
             |  doesn't need `derives Effect`.
             |
             |  Fix one of:
             |    (a) Remove `derives Effect` if this object holds only pure helpers — make it
             |        a plain `object` or `final case class`.
             |    (b) Add the IO method that justifies this being an Effect.
             |""".stripMargin
        else
          s"""Effect rule 4 violation in $displayName:
             |  All `_!` methods are private: ${bangs.map(_.name).mkString(", ")}.
             |
             |  At least one `_!` method must be overridable (public or `protected`) so fakes
             |  — which extend `$displayName` and override the method — can substitute the
             |  effect. A `private` method is invisible to subclasses; Scala will not accept an
             |  override and the fake pattern silently breaks.
             |
             |  Private `_!` helpers are allowed for internal decomposition (small leaf calls
             |  composed by a public `_!`), but the contract surface — the methods callers
             |  actually invoke — must be overridable.
             |
             |  Fix: change the visibility of at least one `_!` method to public or
             |  `protected`.
             |""".stripMargin
      report.errorAndAbort(msg)

  /** Rule 4 as seen from a REGISTRY field. The bang-less arm gets its own message because the
    * `derives Effect` one ("this isn't an Effect — drop the derives clause") prescribes the wrong
    * fix for a registry: the field must either leave the registry (pure value) or gain a port trait
    * (unwrapped effectful client). Keep this corrective story aligned with
    * `PortSubstitutionMacro.abortNotAPort` (framework/jvm), which states the same invariant at the
    * derivation sites where no `EffectRegistry` is summoned — hand-built fixtures and the
    * simulator's own boot.
    */
  private def checkRule4RegistryFieldIsPort(using
      q: Quotes
  )(
      registryName: String,
      fieldName: String,
      fieldType: q.reflect.TypeRepr,
      methods: List[q.reflect.Symbol]
  ): Unit =
    import q.reflect.*

    val bangs = methods.filter(_.name.endsWith("_!"))
    val overridable = bangs.filter { m =>
      !m.flags.is(Flags.Private) && m.privateWithin.isEmpty
    }

    if overridable.isEmpty then
      val msg =
        if bangs.isEmpty then s"""Effect rule 4 violation in $registryName.$fieldName:
             |  A ports registry holds side-effecting PORTS only: a narrow trait with at least
             |  one public `_!` method. `$fieldName: ${fieldType.show}` exposes none, so nothing
             |  marks it as a way out of the app — it would take no fake under a scenario and no
             |  journal entry in a command.
             |
             |  Two ways to land here, with opposite fixes:
             |
             |  (a) The field is PURE — a config value, a formatter, a lookup table. Then it is
             |      not an effect and does not belong in this registry: pass it where it is used,
             |      or make it a constructor parameter of the port that needs it.
             |
             |  (b) The field IS effectful, but its type does not follow the `_!` convention —
             |      usually a third-party client you do not control. That is the dangerous case:
             |      it reaches the outside world while looking pure to every check the framework
             |      has. Wrap it in a port trait of your own and register the TRAIT.
             |
             |  See the `external-effect` skill for the full trait + Live + fake pattern.
             |""".stripMargin
        else
          val privateBangNames = bangs.map(_.name).mkString(", ")
          s"""Effect rule 4 violation in $registryName.$fieldName:
             |  All `_!` methods on ${fieldType.show} are private: $privateBangNames.
             |
             |  At least one `_!` method must be overridable (public or `protected`) so a fake
             |  can extend the port and substitute the effect; a `private` method is invisible to
             |  subclasses, so the fake pattern silently breaks.
             |
             |  Fix: change the visibility of at least one `_!` method to public or `protected`.
             |""".stripMargin
      report.errorAndAbort(msg)

  // Effect ports cannot expose mutable fields.

  private def checkRule5NoVar(using
      q: Quotes
  )(
      displayName: String,
      sym: q.reflect.Symbol
  ): Unit =
    import q.reflect.*
    val vars = sym.fieldMembers.filter(_.flags.is(Flags.Mutable))
    if vars.nonEmpty then
      val plural = if vars.size > 1 then "s" else ""
      report.errorAndAbort(
        s"""Effect rule 5 violation in $displayName:
           |  Found `var` declaration$plural: ${vars.map(_.name).mkString(", ")}.
           |
           |  Ports must not hold mutable state. State that needs to persist across handler
           |  invocations belongs in the event log (declare it as an entity and emit
           |  EventDrafts). State scoped to a single `_!` call: use a local `val` inside the
           |  method.
           |
           |  Why: mutable state breaks replay determinism (a fresh runtime rebuilds state from
           |  the log; effect instances start clean) and fake substitutability (a fake can't
           |  reset another instance's hidden var).
           |
           |  Fix: remove the `var`. If it captures shared resources (HTTP connection pool, SDK
           |  client), use a `val` initialized once at object construction.
           |""".stripMargin
      )

  // Rule 8 typing makes pure-to-_! calls fail to compile; no body walk.

  private[marcel] val capabilityFqns: Set[String] = Set(
    "marcel.effects.ReadEffect",
    "marcel.effects.IdempotentWriteEffect",
    "marcel.effects.NonIdempotentWriteEffect",
    "marcel.effects.ConvergentWriteEffect"
  )

  private val capabilityChoice: String =
    """|  Ask: does it read or write, and may the call happen twice? A call whose only
       |  purpose is its answer (a GET, a query sent by POST, an LLM call) →
       |  ReadEffect, whatever it costs. A write that may repeat (an upsert, setting a
       |  value, deleting by key) → IdempotentWriteEffect, available in event handlers
       |  and jobs. A write that must not happen twice (money, messages, creating
       |  provider records) → NonIdempotentWriteEffect, available only in tracked
       |  effect handlers, which guard the call. Mirroring app state into another
       |  system → ConvergentWriteEffect, from a LatestJobHandler.
       |
       |  Commands, server queries, webhooks and data migrations can be evaluated and
       |  never commit, so they hold only ReadEffect. A command emits the event or
       |  EffectRequested whose handler writes; a server query only reads. See the
       |  external-effect skill.
       |""".stripMargin

  // `_!` methods declare one effect capability; pure methods declare none.

  private def checkRule8EffectDiscipline(using
      q: Quotes
  )(
      displayName: String,
      methods: List[q.reflect.Symbol]
  ): Unit =
    import q.reflect.*

    // Only contextual clauses count: a plain parameter is data, not permission.
    def capabilityParams(m: Symbol): List[String] =
      m.tree match
        case d: DefDef =>
          d.termParamss
            .filter(clause => clause.isGiven || clause.isImplicit)
            .flatMap(_.params)
            .flatMap { p =>
              val fqn = p.tpt.tpe.dealias.typeSymbol.fullName
              if capabilityFqns.contains(fqn) then List(fqn) else Nil
            }
        case _ => Nil

    methods.foreach { m =>
      if m.name.endsWith("_!") then
        capabilityParams(m) match
          case List(_) => ()
          case Nil =>
            report.errorAndAbort(
              s"""Effect rule 8 violation in $displayName.${m.name}:
                 |  `_!` method does not declare its effect discipline.
                 |
                 |  Every `_!` method — public or private — must take exactly one effect
                 |  capability as a contextual parameter:
                 |
                 |      def ${m.name}(...)(using ReadEffect): Either[PortFailure[Err], Out]
                 |      def ${m.name}(...)(using IdempotentWriteEffect): Either[PortFailure[Err], Out]
                 |      def ${m.name}(...)(using NonIdempotentWriteEffect): Either[PortFailure[Err], Out]
                 |      def ${m.name}(..., sourceVersion: Long)(using ConvergentWriteEffect): Out
                 |
$capabilityChoice
                 |  For a private `_!` leaf called from public `_!` methods, the capability
                 |  flows from the caller — just add the same `using` clause. The requirement is
                 |  what stops a pure `final` helper from calling the leaf directly.
                 |""".stripMargin
            )
          case more =>
            report.errorAndAbort(
              s"""Effect rule 8 violation in $displayName.${m.name}:
                 |  Method declares ${more.size} effect capabilities; exactly one is required.
                 |
                 |  Pick the one that matches the call. Holding a write already grants
                 |  ReadEffect, and NonIdempotentWriteEffect grants IdempotentWriteEffect
                 |  (given conversions), so requiring two is never needed.
                 |""".stripMargin
            )
      else
        capabilityParams(m) match
          case Nil => ()
          case _ =>
            report.errorAndAbort(
              s"""Effect rule 8 violation in $displayName.${m.name}:
                 |  Method does NOT end in `_!` (so by convention it is pure) but declares an
                 |  effect capability as a contextual parameter.
                 |
                 |  A pure method holding a capability could legally call `_!` methods —
                 |  laundering IO behind a pure name. The whole point of the capability is that
                 |  pure code cannot summon it, so any call chain that reaches IO must be made
                 |  of `_!`-named methods (rule 6).
                 |
                 |  Fix one of:
                 |    (a) Remove the capability parameter if `${m.name}` is genuinely pure.
                 |    (b) Rename to `${m.name}_!` if it (transitively) performs IO — the suffix
                 |        propagates upward by design.
                 |""".stripMargin
            )
    }

  // EffectRegistry needs the same async-return and capability checks without source trees.
  // `Symbol.tree` is unavailable for symbols loaded from a JAR (the framework's builtin port
  // traits, seen from an app compile), so the registry path inspects `memberType` instead.

  private def checkRule3NoAsyncReturnTyped(using
      q: Quotes
  )(
      displayName: String,
      owner: q.reflect.TypeRepr,
      methods: List[q.reflect.Symbol]
  ): Unit =
    import q.reflect.*

    def isAsyncSym(s: Symbol): Boolean =
      s != Symbol.noSymbol && asyncTypeFqns.contains(s.fullName)

    def containsAsync(t: TypeRepr): Boolean =
      isAsyncSym(t.typeSymbol) || (t.dealias match
        case AppliedType(ctor, args) =>
          isAsyncSym(ctor.typeSymbol) || args.exists(containsAsync)
        case _ => false)

    def finalResult(t: TypeRepr): TypeRepr = t match
      case mt: MethodType => finalResult(mt.resType)
      case pt: PolyType => finalResult(pt.resType)
      case ByNameType(r) => finalResult(r)
      case r => r

    methods.foreach { m =>
      val rt = finalResult(owner.memberType(m))
      if containsAsync(rt) then
        report.errorAndAbort(
          s"""Effect rule 3 violation in $displayName.${m.name}:
             |  Return type contains an async wrapper (Future / IO / Task / ZIO / ...):
             |      ${rt.show}
             |
             |  Ports must return synchronous values. The Marcel runtime invokes ports on
             |  a virtual-thread blocking pool, so blocking inline is fine — but propagating an
             |  async wrapper upward defeats replay determinism and fake substitutability.
             |
             |  Fix: await inline with a finite timeout in the `_!` body and return a
             |  synchronous `Either`. See the external-effect skill.
             |""".stripMargin
        )
    }

  private def checkRule8EffectDisciplineTyped(using
      q: Quotes
  )(
      displayName: String,
      owner: q.reflect.TypeRepr,
      methods: List[q.reflect.Symbol]
  ): Unit =
    import q.reflect.*

    def capabilityCount(t: TypeRepr): Int = t match
      case mt: MethodType =>
        val own =
          if mt.isImplicit then
            mt.paramTypes.count(p => capabilityFqns.contains(p.dealias.typeSymbol.fullName))
          else 0
        own + capabilityCount(mt.resType)
      case pt: PolyType => capabilityCount(pt.resType)
      case _ => 0

    methods.foreach { m =>
      val count = capabilityCount(owner.memberType(m))
      if m.name.endsWith("_!") then
        count match
          case 1 => ()
          case 0 =>
            report.errorAndAbort(
              s"""Effect rule 8 violation in $displayName.${m.name}:
                 |  `_!` method does not declare its effect discipline.
                 |
                 |  Every `_!` method — public or private — must take exactly one effect
                 |  capability as a contextual parameter:
                 |
                 |      def ${m.name}(...)(using ReadEffect): Either[PortFailure[Err], Out]
                 |      def ${m.name}(...)(using IdempotentWriteEffect): Either[PortFailure[Err], Out]
                 |      def ${m.name}(...)(using NonIdempotentWriteEffect): Either[PortFailure[Err], Out]
                 |      def ${m.name}(..., sourceVersion: Long)(using ConvergentWriteEffect): Out
                 |
$capabilityChoice                 |""".stripMargin
            )
          case n =>
            report.errorAndAbort(
              s"""Effect rule 8 violation in $displayName.${m.name}:
                 |  Method declares $n effect capabilities; exactly one is required.
                 |
                 |  Holding a write already grants ReadEffect, and NonIdempotentWriteEffect
                 |  grants IdempotentWriteEffect (given conversions), so requiring two is never
                 |  needed.
                 |""".stripMargin
            )
      else if count > 0 then
        report.errorAndAbort(
          s"""Effect rule 8 violation in $displayName.${m.name}:
             |  Method does NOT end in `_!` (so by convention it is pure) but declares an
             |  effect capability as a contextual parameter.
             |
             |  A pure method holding a capability could legally call `_!` methods —
             |  laundering IO behind a pure name (rule 6).
             |
             |  Fix one of:
             |    (a) Remove the capability parameter if `${m.name}` is genuinely pure.
             |    (b) Rename to `${m.name}_!` if it (transitively) performs IO.
             |""".stripMargin
        )
    }

  private def checkRule9PortFailure(using
      q: Quotes
  )(
      displayName: String,
      methodName: String,
      result: q.reflect.TypeRepr,
      isNonIdempotentWrite: Boolean
  ): Unit =
    import q.reflect.*

    def abort(problem: String): Nothing =
      report.errorAndAbort(
        s"""Effect rule 9 violation in $displayName.$methodName:
           |  $problem
           |
           |  A `_!` method that can fail returns its failures as `PortFailure[Err]`:
           |
           |      def $methodName(...)(using ReadEffect): Either[PortFailure[Err], Out]
           |
           |  `PortFailure.Known(error)` is a definitive answer from the provider (nothing took
           |  effect); `NotSent`, `OutcomeUnknown` and `KeyConflict` tell the runtime whether a
           |  retry is safe.
           |
           |${KnownErrorType.fix}
           |""".stripMargin
      )

    val eitherClass = Symbol.requiredClass("scala.util.Either")
    result.dealias match
      case AppliedType(either, List(left, _)) if either.typeSymbol == eitherClass =>
        left.dealias match
          case AppliedType(failure, List(err))
              if failure.typeSymbol.fullName == "marcel.effects.PortFailure" =>
            KnownErrorType.problem(err).foreach(abort)
          case other =>
            abort(
              s"The method returns `Either[${other.show(using Printer.TypeReprShortCode)}, ...]`; " +
                "its left must be `PortFailure[Err]`."
            )
      case narrower if narrower.baseClasses.contains(eitherClass) =>
        abort(
          s"The method returns `${narrower.show(using Printer.TypeReprShortCode)}`; declare " +
            "its result as `Either[PortFailure[Err], A]`."
        )
      case other if isNonIdempotentWrite =>
        abort(
          s"The method requires NonIdempotentWriteEffect but returns " +
            s"`${other.show(using Printer.TypeReprShortCode)}`; the runtime boundary " +
            "must see whether the provider acted, so it returns `Either[PortFailure[Err], A]`."
        )
      case _ => ()

  private def checkRule9PortFailureTree(using
      q: Quotes
  )(
      displayName: String,
      methods: List[q.reflect.Symbol]
  ): Unit =
    import q.reflect.*
    val nonIdempotentWriteFqn = "marcel.effects.NonIdempotentWriteEffect"
    methods.foreach { method =>
      method.tree match
        case d: DefDef if method.name.endsWith("_!") =>
          val isNonIdempotentWrite = d.termParamss
            .filter(clause => clause.isGiven || clause.isImplicit)
            .flatMap(_.params)
            .exists(_.tpt.tpe.dealias.typeSymbol.fullName == nonIdempotentWriteFqn)
          checkRule9PortFailure(displayName, method.name, d.returnTpt.tpe, isNonIdempotentWrite)
        case _ => ()
    }

  private def checkRule9PortFailureTyped(using
      q: Quotes
  )(
      displayName: String,
      owner: q.reflect.TypeRepr,
      methods: List[q.reflect.Symbol]
  ): Unit =
    import q.reflect.*

    val nonIdempotentWriteFqn = "marcel.effects.NonIdempotentWriteEffect"

    def hasNonIdempotentWriteCapability(t: TypeRepr): Boolean = t match
      case mt: MethodType =>
        val own = mt.isImplicit && mt.paramTypes.exists(
          _.dealias.typeSymbol.fullName == nonIdempotentWriteFqn
        )
        own || hasNonIdempotentWriteCapability(mt.resType)
      case pt: PolyType => hasNonIdempotentWriteCapability(pt.resType)
      case _ => false

    def finalResult(t: TypeRepr): TypeRepr = t match
      case mt: MethodType => finalResult(mt.resType)
      case pt: PolyType => finalResult(pt.resType)
      case ByNameType(result) => finalResult(result)
      case result => result

    methods.filter(_.name.endsWith("_!")).foreach { method =>
      val methodType = owner.memberType(method)
      checkRule9PortFailure(
        displayName,
        method.name,
        finalResult(methodType),
        hasNonIdempotentWriteCapability(methodType)
      )
    }

  /** Latest-state external writes are safe only when the destination can reject stale attempts.
    * Requiring an explicit monotonic `sourceVersion: Long` makes that contract visible in every
    * call and gives wrappers/fakes a stable fence value to enforce.
    */
  private def checkRule10ConvergentFence(using
      q: Quotes
  )(
      displayName: String,
      methods: List[q.reflect.Symbol]
  ): Unit =
    import q.reflect.*
    val convergentWriteFqn = "marcel.effects.ConvergentWriteEffect"
    methods.foreach { method =>
      method.tree match
        case d: DefDef =>
          val hasConvergentWrite = d.termParamss
            .filter(clause => clause.isGiven || clause.isImplicit)
            .flatMap(_.params)
            .exists(_.tpt.tpe.dealias.typeSymbol.fullName == convergentWriteFqn)
          if hasConvergentWrite then
            val hasFence = d.termParamss
              .filterNot(clause => clause.isGiven || clause.isImplicit)
              .flatMap(_.params)
              .exists(p => p.name == "sourceVersion" && p.tpt.tpe.dealias =:= TypeRepr.of[Long])
            if !hasFence then
              report.errorAndAbort(
                s"Effect rule 10 violation in $displayName.${method.name}: " +
                  "a ConvergentWriteEffect method must declare `sourceVersion: Long`; the destination " +
                  "must conditionally apply only versions newer than its recorded version."
              )
        case _ => ()
    }

  private def checkRule10ConvergentFenceTyped(using
      q: Quotes
  )(
      displayName: String,
      owner: q.reflect.TypeRepr,
      methods: List[q.reflect.Symbol]
  ): Unit =
    import q.reflect.*
    val convergentWriteFqn = "marcel.effects.ConvergentWriteEffect"

    def inspect(
        t: TypeRepr,
        foundCapability: Boolean = false,
        foundFence: Boolean = false
    ): (Boolean, Boolean) = t match
      case mt: MethodType =>
        val capability = foundCapability || (
          mt.isImplicit && mt.paramTypes.exists(_.dealias.typeSymbol.fullName == convergentWriteFqn)
        )
        val fence = foundFence || (!mt.isImplicit && mt.paramNames.zip(mt.paramTypes).exists {
          case (name, tpe) => name == "sourceVersion" && tpe.dealias =:= TypeRepr.of[Long]
        })
        inspect(mt.resType, capability, fence)
      case pt: PolyType => inspect(pt.resType, foundCapability, foundFence)
      case _ => (foundCapability, foundFence)

    methods.foreach { method =>
      val (hasCapability, hasFence) = inspect(owner.memberType(method))
      if hasCapability && !hasFence then
        report.errorAndAbort(
          s"Effect rule 10 violation in $displayName.${method.name}: " +
            "a ConvergentWriteEffect method must declare `sourceVersion: Long`; the destination must " +
            "conditionally apply only versions newer than its recorded version."
        )
    }

  // `_!` must be a suffix, never an interior marker.

  private def checkRule7SuffixWellFormed(using
      q: Quotes
  )(
      displayName: String,
      methods: List[q.reflect.Symbol]
  ): Unit =
    import q.reflect.*

    val malformed = methods.filter { m =>
      val n = m.name
      if n.endsWith("_!") then
        val prefix = n.dropRight(2)
        prefix.isEmpty || prefix.endsWith("_")
      else n.contains("_!")
    }

    if malformed.nonEmpty then
      val plural = if malformed.size > 1 then "s" else ""
      val names = malformed.map(_.name).mkString(", ")
      report.errorAndAbort(
        s"""Effect rule 7 violation in $displayName:
           |  Method name$plural with malformed `_!` suffix: $names.
           |
           |  The IO marker is exactly `_!` at the end of the method name — no leading
           |  underscore on the prefix, no `_!` in the middle. Reject:
           |    foo__!     (double underscore before `!`)
           |    foo_!_     (suffix has trailing underscore — not actually a suffix)
           |    fo_!o      (`_!` appears in the middle)
           |    _!         (no name before the suffix)
           |  Accept:
           |    foo_!      (clean suffix on a non-trailing-underscore name)
           |    rawCall_!  (clean suffix)
           |
           |  Fix: rename the method$plural to a well-formed identifier.
           |""".stripMargin
      )
