package marcel.effects

import io.circe.{Encoder, Json}
import marcel.macros.EffectMacro

import scala.quoted.*

/** Implementation of `EffectRewire.derived`: traces every public `_!` call of a registry port.
  *
  * The trace shows an argument or result through its `io.circe.Encoder` when one exists, else its
  * `toString`; a `SensitiveValue` argument as a keyed placeholder, and a `Random` result as
  * `<redacted:random>`. A missing encoder is never a compile error.
  *
  * Error messages state what fired, name the offending field or method, and end with a `Fix:`.
  */
object EffectRewireMacro:

  def impl[Ports: Type](using q: Quotes): Expr[EffectRewire[Ports]] =
    import q.reflect.*
    val tpe = TypeRepr.of[Ports].dealias
    val sym = tpe.typeSymbol

    val isPlainCaseClass =
      sym.isClassDef && sym.flags.is(Flags.Case) && (tpe match
        case AppliedType(_, _) => false
        case _ => true)

    if tpe =:= TypeRepr.of[Unit] then '{ EffectRewire.noop[Ports] }
    else if !isPlainCaseClass then
      report.errorAndAbort(
        s"""EffectRewire derivation error for ${tpe.show}:
           |  An app's command-ports registry must be a non-generic case class (one field per
           |  registered port), or Unit when the app has no ports. Each evaluation rebuilds the
           |  registry to trace its calls and give it the invocation's Clock and Random.
           |
           |  Fix: declare `case class CommandPorts(<port>: <PortTrait>, ...)` and use that type
           |  as MarcelApp's CPorts parameter. Command handlers must call external systems only
           |  through the `ports` value passed to `handle`.
           |""".stripMargin
      )
    else if sym.caseFields.forall(f => publicBangs(tpe.memberType(f)).isEmpty) then
      '{ EffectRewire.noop[Ports] }
    else
      // A Lambda, not a nested quote: nested splices trip -Xcheck-macros.
      val fnType = MethodType(List("ports", "evaluation"))(
        _ => List(TypeRepr.of[Ports], TypeRepr.of[JournalEvaluation]),
        _ => TypeRepr.of[Ports]
      )
      val lam = Lambda(
        Symbol.spliceOwner,
        fnType,
        (meth, args) =>
          rewireBody[Ports](
            args(0).asInstanceOf[Term].asExprOf[Ports],
            Some(args(1).asInstanceOf[Term].asExprOf[JournalEvaluation]),
            meth
          ).asTerm.changeOwner(meth)
      )
      '{ EffectRewire.fromFunction[Ports](${ lam.asExprOf[(Ports, JournalEvaluation) => Ports] }) }

  /** Derive the same registry/port boundary shape as [[impl]], but guard only public methods whose
    * contextual capability is `NonIdempotentWriteEffect`. Other methods delegate unchanged.
    */
  def operationGuardImpl[Ports: Type](using q: Quotes): Expr[EffectOperationGuard[Ports]] =
    import q.reflect.*
    val tpe = TypeRepr.of[Ports].dealias
    val sym = tpe.typeSymbol
    val isPlainCaseClass =
      sym.isClassDef && sym.flags.is(Flags.Case) && (tpe match
        case AppliedType(_, _) => false
        case _ => true)

    if tpe =:= TypeRepr.of[Unit] then '{ EffectOperationGuard.noop[Ports] }
    else if !isPlainCaseClass then
      report.errorAndAbort(
        s"""EffectOperationGuard derivation error for ${tpe.show}:
           |  An app's full ports registry must be a non-generic case class (one field per
           |  registered port), or Unit when the app has no ports. A non-case registry cannot
           |  be reconstructed with guarded port wrappers, so accepting it would silently disable
           |  the tracked-effect provider-operation fence.
           |
           |  Fix: declare `case class Ports(<port>: <PortTrait>, ...)` and use that type as
           |  MarcelApp's EPorts parameter. Effect handlers must call providers through the `ports`
           |  value passed to `handle`; separately captured/global Live values are outside the
           |  registered-port boundary and are unsupported.
           |""".stripMargin
      )
    else if sym.caseFields.forall(f => publicBangs(tpe.memberType(f)).isEmpty) then
      '{ EffectOperationGuard.noop[Ports] }
    else
      val fnType = MethodType(List("ports"))(
        _ => List(TypeRepr.of[Ports]),
        _ => TypeRepr.of[Ports]
      )
      val lam = Lambda(
        Symbol.spliceOwner,
        fnType,
        (meth, args) =>
          rewireBody[Ports](
            args(0).asInstanceOf[Term].asExprOf[Ports],
            None,
            meth
          ).asTerm.changeOwner(meth)
      )
      '{ EffectOperationGuard.fromFunction[Ports](${ lam.asExprOf[Ports => Ports] }) }

  /** Public `_!` methods of a port type, the surface the wrapper journals. Also the framework's
    * single structural definition of "this registry field is a port" — `PortSubstitutionMacro`
    * reads it so tracing, the operation fence, and fake substitution never disagree.
    */
  private[effects] def publicBangs(using q: Quotes)(t: q.reflect.TypeRepr): List[q.reflect.Symbol] =
    import q.reflect.*
    t.typeSymbol.methodMembers.filter { m =>
      m.name.endsWith("_!") &&
      !m.isClassConstructor &&
      !m.flags.is(Flags.Private) && !m.flags.is(Flags.Protected) &&
      m.privateWithin.isEmpty &&
      !m.flags.is(Flags.Synthetic) && !m.flags.is(Flags.Artifact)
    }

  private def rewireBody[Ports: Type](using
      q: Quotes
  )(
      ports: Expr[Ports],
      evaluation: Option[Expr[JournalEvaluation]],
      owner: q.reflect.Symbol
  ): Expr[Ports] =
    import q.reflect.*
    val tpe = TypeRepr.of[Ports].dealias
    val sym = tpe.typeSymbol

    val termParamLists =
      sym.primaryConstructor.paramSymss.filterNot(_.exists(_.isTypeParam))
    if termParamLists.sizeIs > 1 then
      report.errorAndAbort(
        s"""EffectRewire derivation error in ${sym.name}:
           |  The ports registry has more than one constructor parameter list. Keep the
           |  registry a flat case class with a single parameter list (one field per port).
           |""".stripMargin
      )

    val args = sym.caseFields.map { f =>
      val ft = tpe.memberType(f).widenTermRefByName
      val orig = Select(ports.asTerm, f)
      if publicBangs(ft).isEmpty then orig
      else wrapPort(sym.name, f.name, ft, orig, evaluation, owner)
    }
    Apply(Select(New(TypeTree.of[Ports]), sym.primaryConstructor), args).asExprOf[Ports]

  /** Generate `{ class traced$f extends <PortType> { ...overrides... }; new traced$f: <PortType> }`
    * delegating to `orig`, journaling every public `_!` call.
    */
  private def wrapPort(using
      q: Quotes
  )(
      registryName: String,
      fieldName: String,
      ft: q.reflect.TypeRepr,
      orig: q.reflect.Term,
      evaluation: Option[Expr[JournalEvaluation]],
      owner: q.reflect.Symbol
  ): q.reflect.Term =
    import q.reflect.*
    val portSym = ft.typeSymbol

    def abortNotSubclassable(reason: String): Nothing =
      report.errorAndAbort(
        s"""EffectRewire derivation error in $registryName.$fieldName:
           |  Declared type ${ft.show} $reason, so the effect-tracing wrapper cannot subclass
           |  it to intercept `_!` calls.
           |
           |  Fix: type the field as the port trait (see the external-effect skill) and keep the
           |  concrete impl as the default value:
           |
           |      case class $registryName(
           |          $fieldName: <PortTrait> = <PortLive>
           |      )
           |""".stripMargin
      )

    if portSym.flags.is(Flags.Module) then abortNotSubclassable("is a singleton object type")
    if portSym.flags.is(Flags.Final) then abortNotSubclassable("is a final class")
    val isTrait = portSym.flags.is(Flags.Trait)
    if !isTrait then
      val ctorParams =
        portSym.primaryConstructor.paramSymss.flatten.filterNot(_.isTypeParam)
      if ctorParams.nonEmpty then
        abortNotSubclassable("is a concrete class with constructor parameters")

    def abortMethod(m: Symbol, reason: String): Nothing =
      report.errorAndAbort(
        s"""EffectRewire derivation error in $registryName.$fieldName (${ft.show}.${m.name}):
           |  $reason
           |
           |  Effect tracing wraps the port's public `_!` surface; keep that surface made of
           |  plain monomorphic public methods (the `derives Effect` rules already point there).
           |""".stripMargin
      )

    val bangs = publicBangs(ft)
    bangs.find(_.flags.is(Flags.Final)).foreach { m =>
      abortMethod(
        m,
        "`_!` method is final — the tracing wrapper cannot override it (Effect rule 1)."
      )
    }
    // Deferred non-`_!` members must be implemented for the wrapper class to be concrete;
    // delegate them to the original port without journaling.
    val deferredOthers = ft.typeSymbol.methodMembers.filter { m =>
      m.flags.is(Flags.Deferred) && !m.name.endsWith("_!") &&
      !m.isClassConstructor && !m.flags.is(Flags.Synthetic) && !m.flags.is(Flags.Artifact)
    }
    deferredOthers.find(m => m.flags.is(Flags.Protected) || m.flags.is(Flags.Private)).foreach {
      m =>
        abortMethod(m, "abstract non-public member — the wrapper cannot delegate to it.")
    }
    val deferredFields = ft.typeSymbol.fieldMembers.filter(_.flags.is(Flags.Deferred))
    deferredFields.headOption.foreach { m =>
      abortMethod(m, "abstract `val` member — port contracts must be methods.")
    }

    val toImplement = bangs ++ deferredOthers
    val overloaded = toImplement.groupBy(_.name).collect { case (n, ms) if ms.sizeIs > 1 => n }
    if overloaded.nonEmpty then
      abortMethod(
        toImplement.head,
        s"overloaded port methods are not supported: ${overloaded.mkString(", ")}."
      )
    toImplement.foreach { m =>
      ft.memberType(m) match
        case _: PolyType =>
          abortMethod(m, "generic (type-parameterized) port methods are not supported.")
        case _ => ()
    }

    val ftTree = ft.asType match
      case '[t] => TypeTree.of[t]
    val parentTypes: List[TypeRepr] =
      if isTrait then List(TypeRepr.of[Object], ft) else List(ft)
    val parentTrees: List[Tree] =
      if isTrait then List(TypeTree.of[Object], ftTree)
      else List(Apply(Select(New(ftTree), portSym.primaryConstructor), Nil))

    def decls(cls: Symbol): List[Symbol] =
      toImplement.map { m =>
        Symbol.newMethod(cls, m.name, ft.memberType(m), Flags.Override, Symbol.noSymbol)
      }

    val cls = Symbol.newClass(
      owner,
      s"traced$$$fieldName",
      parentTypes,
      decls,
      selfType = None
    )

    def delegateCall(m: Symbol, argss: List[List[Tree]]): Term =
      argss.foldLeft[Term](Select(orig, m)) { (acc, params) =>
        Apply(acc, params.collect { case t: Term => t })
      }

    val bangNames = bangs.map(_.name).toSet
    val redactResults = ft <:< TypeRepr.of[Random]
    val methodDefs = toImplement.map { m =>
      val ms = cls.declaredMethod(m.name).head
      DefDef(
        ms,
        argss =>
          val delegate = delegateCall(m, argss)
          if !bangNames.contains(m.name) then Some(delegate)
          else
            Some(
              evaluation match
                case Some(value) =>
                  journaledBody(fieldName, m.name, ms, argss, delegate, value, redactResults)
                case None => guardedBody(fieldName, m.name, ms, argss, delegate)
            )
      )
    }

    val clsDef = ClassDef(cls, parentTrees, methodDefs)
    val instance =
      Typed(Apply(Select(New(TypeIdent(cls)), cls.primaryConstructor), Nil), ftTree)
    Block(List(clsDef), instance)

  private def guardedBody(using
      q: Quotes
  )(
      portName: String,
      methodName: String,
      ms: q.reflect.Symbol,
      argss: List[List[q.reflect.Tree]],
      delegate: q.reflect.Term
  ): q.reflect.Term =
    import q.reflect.*
    val unsafe = argss.flatten.collect { case t: Term => t }.exists { term =>
      term.tpe.widenTermRefByName.dealias.typeSymbol.fullName ==
        "marcel.effects.NonIdempotentWriteEffect"
    }
    if !unsafe then delegate
    else
      def finalResult(t: TypeRepr): TypeRepr = t match
        case mt: MethodType => finalResult(mt.resType)
        case ByNameType(result) => finalResult(result)
        case result => result

      val resultType = finalResult(delegate.tpe.widen)
      val portResult = resultType.dealias match
        case AppliedType(either, List(left, value))
            if either.typeSymbol.fullName == "scala.util.Either" =>
          left.dealias match
            case AppliedType(failure, List(error))
                if failure.typeSymbol.fullName == "marcel.effects.PortFailure" =>
              Some(error -> value)
            case _ => None
        case _ => None
      portResult match
        case Some((error, value)) =>
          error.asType match
            case '[err] =>
              value.asType match
                case '[result] =>
                  val call = delegate.asExprOf[Either[PortFailure[err], result]]
                  '{
                    EffectCall.unsafeProviderOperation[err, result](
                      ${ Expr(portName) },
                      ${ Expr(methodName) }
                    )($call)
                  }.asTerm.changeOwner(ms)
        case None =>
          report.errorAndAbort(
            s"""EffectOperationGuard derivation error in $portName.$methodName:
               |  An `_!` method requiring NonIdempotentWriteEffect must return
               |  `Either[PortFailure[Err], A]`, but found ${resultType.show(using
                Printer.TypeReprShortCode
              )}.
               |
               |  The tracked-effect boundary must observe whether the provider succeeded, refused
               |  with a known error, was never reached, or has an unknown outcome.
               |
               |  Fix: return `Either[PortFailure[Err], A]` from the port method.
               |""".stripMargin
          )

  private def journaledBody(using
      q: Quotes
  )(
      portName: String,
      methodName: String,
      ms: q.reflect.Symbol,
      argss: List[List[q.reflect.Tree]],
      delegate: q.reflect.Term,
      evaluation: Expr[JournalEvaluation],
      redactResult: Boolean
  ): q.reflect.Term =
    import q.reflect.*
    val paramTerms: List[Term] = argss.flatten
      .collect { case t: Term => t }
      .filterNot(t =>
        EffectMacro.capabilityFqns.contains(
          t.tpe.widenTermRefByName.dealias.typeSymbol.fullName
        )
      )

    def finalResult(t: TypeRepr): TypeRepr = t match
      case mt: MethodType => finalResult(mt.resType)
      case ByNameType(r) => finalResult(r)
      case r => r

    val rt = finalResult(delegate.tpe.widen)

    val arguments: List[Expr[CallArgument]] = paramTerms.map { t =>
      val nm = Expr(t.symbol.name)
      t.tpe.widenTermRefByName.widen.asType match
        case '[p] =>
          val v = t.asExprOf[p]
          val argument: Expr[CallArgument] = Expr.summon[Encoder[p]] match
            case Some(e) => '{ CallArgument.encoded($nm, $e($v)) }
            case None => '{ CallArgument.fromToString($nm, $v) }
          Expr.summon[marcel.values.SensitiveValue[p]] match
            case Some(_) => '{ $argument.redacted }
            case None => argument
    }
    val portCall: Expr[PortCall] = '{
      PortCall(
        ${ Expr(portName) },
        ${ Expr(methodName) },
        ${ Expr(rt.dealias.show) },
        List(${ Varargs(arguments) }*)
      )
    }

    rt.asType match
      case '[r] =>
        val delegateExpr = delegate.asExprOf[r]
        val encResult: Expr[r => Json] =
          if redactResult then '{ (_: r) => Json.fromString("<redacted:random>") }
          else
            Expr.summon[Encoder[r]] match
              case Some(e) => '{ (res: r) => $e(res) }
              case None => '{ (res: r) => Json.fromString(String.valueOf(res)) }
        '{
          $evaluation.call[r]($portCall)($delegateExpr)($encResult)
        }.asTerm.changeOwner(ms)
