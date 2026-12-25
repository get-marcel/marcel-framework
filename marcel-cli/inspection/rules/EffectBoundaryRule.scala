package marcel.cli.inspection.rules

import marcel.cli.inspection.tasty.*
import marcel.cli.report.*
import scala.collection.mutable
import scala.quoted.Quotes

/** Typed TASTy checks enforce only the recognized effect-handler boundary. */
object EffectBoundaryRule:

  private enum Remedy(val hint: String):
    case PortedCall
        extends Remedy(
          "Move provider IO behind an Effect port and call its `_!` method through the handler's effects parameter."
        )
    case PortedAccess
        extends Remedy(
          "Read environment/configuration behind an Effect port through the handler's effects parameter."
        )
    case LiveQuery
        extends Remedy(
          "A live query's run reads only db, its arguments and its access proof: pass the date as an argument instead of reading the clock, and declare a read of an external service or a secret as an external-query."
        )
    case AsyncPort
        extends Remedy(
          "Call the supplied effect port synchronously in the handler; await async provider APIs inside the port implementation."
        )
    case PortReceiver
        extends Remedy(
          "Call the port through the handler's effects parameter (a local alias derived from it is allowed)."
        )
    case AsyncSecretCapture
        extends Remedy(
          "Keep API keys, OAuth credentials, signing secrets, provider endpoints, and sender configuration inside the port implementation; persist only non-secret domain delivery data."
        )

  private final case class Finding(code: InspectionCode, message: String, remedy: Remedy)

  private enum DirectIoUse(val verb: String):
    case Call extends DirectIoUse("call")
    case Access extends DirectIoUse("access")

  private[cli] final class Collector(sources: WorkspaceSources)
      extends TastyPass[List[Diagnostic]](sources, Nil):

    protected def read(using quotes: Quotes)(tasty: WorkspaceTasty[quotes.type]): List[Diagnostic] =
      import quotes.reflect.*

      val framework = tasty.framework
      val issues = mutable.ListBuffer.empty[(Diagnostic, Remedy)]

      val handlerBases = List(
        FrameworkMarker.CommandHandler -> 2,
        FrameworkMarker.EffectHandler -> 1,
        FrameworkMarker.EventHandler -> 1,
        FrameworkMarker.JobHandler -> 1,
        FrameworkMarker.WebhookHandler -> 1
      )
      val handlerMarkers = handlerBases.map(_._1).toSet
      val liveQueryHandlers: Set[FrameworkMarker] = Set(FrameworkMarker.LiveQueryHandler)

      def sourceOf(tree: Tree): Option[SourceLocation] = tasty.sources.spannedLocation(tree.pos)

      def renderCallTarget(symbol: Symbol): String =
        Iterator
          .iterate(symbol)(_.maybeOwner)
          .takeWhile(owner => owner.exists && owner.fullName != "app")
          .filterNot(owner => Set("<root>", "<empty>", "<none>").contains(owner.name))
          .map(AppDefinitions.refOf(_))
          .toList
          .reverse
          .mkString(".")

      def renderCallPath(reversedPath: List[Symbol]): String =
        reversedPath.reverseIterator
          .map(renderCallTarget)
          .mkString(" → ")

      def add(tree: Tree, finding: Finding, reversedPath: List[Symbol] = Nil): Unit =
        val message =
          if reversedPath.sizeIs > 2 then
            s"${finding.message}. Reached through ${renderCallPath(reversedPath)}."
          else finding.message
        sourceOf(tree).foreach { source =>
          val diagnostic = Diagnostic(
            finding.code,
            source.file,
            message,
            hint = Some(finding.remedy.hint),
            source = Some(source)
          )
          issues += diagnostic -> finding.remedy
        }

      val immutableAliases = mutable.Map.empty[Symbol, Tree]
      val secretOrigins = mutable.Map.empty[Symbol, Tree]

      def constructsAsyncWork(application: Apply): Boolean =
        val constructed = application.tpe.widenTermRefByName
        framework.isTypeConformingToAny(
          constructed,
          Set(FrameworkMarker.EffectRequested, FrameworkMarker.JobRequested)
        )

      def containsSecretResolution(tree: Tree): Boolean =
        val expandedAliases = mutable.Set.empty[Symbol]
        var found = false
        object secretTraverser extends TreeTraverser:
          override def traverseTree(current: Tree)(owner: Symbol): Unit =
            if found then ()
            else
              current match
                case term: Term
                    if framework.isTypeOfAnyMarker(
                      term.tpe.widenTermRefByName,
                      Set(FrameworkMarker.Secret)
                    ) =>
                  found = true
                case ident: Ident if expandedAliases.add(ident.symbol) =>
                  secretOrigins.get(ident.symbol).foreach(traverseTree(_)(owner))
                  if !found then immutableAliases.get(ident.symbol).foreach(traverseTree(_)(owner))
                  if !found then super.traverseTree(current)(owner)
                case _ => super.traverseTree(current)(owner)
        secretTraverser.traverseTree(tree)(Symbol.spliceOwner)
        found

      def handlerPorts(definition: ClassDef): Option[TypeRepr] =
        handlerBases.iterator
          .flatMap((marker, index) =>
            framework.baseType(definition.symbol, marker).collect {
              case AppliedType(_, arguments) if arguments.size > index => arguments(index)
            }
          )
          .nextOption()

      def samePorts(candidate: TypeRepr, ports: TypeRepr): Boolean =
        candidate.dealias.simplified =:= ports.dealias.simplified

      val effectCapabilities: Set[FrameworkMarker] = Set(
        FrameworkMarker.ReadEffect,
        FrameworkMarker.IdempotentWriteEffect,
        FrameworkMarker.NonIdempotentWriteEffect,
        FrameworkMarker.ConvergentWriteEffect
      )

      def hasEffectCapability(tpe: TypeRepr): Boolean = tpe match
        case method: MethodType =>
          (method.isImplicit && method.paramTypes.exists(parameter =>
            framework.isTypeOfAnyMarker(parameter, effectCapabilities)
          )) || hasEffectCapability(method.resType)
        case poly: PolyType => hasEffectCapability(poly.resType)
        case _ => false

      def isEffectPortMethod(receiver: Term, symbol: Symbol): Boolean =
        symbol.name.endsWith("_!") &&
          hasEffectCapability(receiver.tpe.widenTermRefByName.memberType(symbol))

      def calledSymbol(tree: Tree): Symbol = tree match
        case TypeApply(function, _) => calledSymbol(function)
        case Inlined(_, _, expression) => calledSymbol(expression)
        case _ => tree.symbol

      def asyncBoundary(function: Tree): Boolean =
        val symbol = calledSymbol(function)
        val owner = symbol.owner.fullName.stripSuffix("$")
        val name = symbol.name
        (owner == "scala.concurrent.Future" &&
          Set(
            "apply",
            "map",
            "flatMap",
            "foreach",
            "onComplete",
            "andThen",
            "transform",
            "transformWith"
          )(
            name
          )) ||
        ((owner == "java.util.concurrent.Executor" ||
          owner == "java.util.concurrent.ExecutorService" ||
          owner == "scala.concurrent.ExecutionContext") &&
          Set("execute", "submit", "invokeAll", "invokeAny")(name)) ||
        (owner.startsWith("java.util.concurrent.CompletableFuture") && name.endsWith("Async")) ||
        (owner == "java.lang.Thread" && (name == "<init>" || name == "startVirtualThread")) ||
        (owner.startsWith("java.lang.Thread.Builder") && name == "start") ||
        (owner == "cats.effect.IO" && Set("apply", "delay", "blocking", "defer")(name))

      def directIo(symbol: Symbol): Boolean =
        if symbol == Symbol.noSymbol then false
        else
          val owner = AppDefinitions.symbolKey(symbol.owner)
          val name = symbol.name
          val fullName = symbol.fullName.replace("$.", ".")
          isExactDirectIo(fullName) ||
          (owner.startsWith("java.time.") && name == "now") ||
          isDirectIoOwner(owner, name) ||
          isRandomIo(owner, name) ||
          isFileMetadataIo(owner, name) ||
          isScalaProcessIo(owner, name) ||
          isKnownSdkClientIo(owner, name)

      def isExactDirectIo(fullName: String): Boolean =
        Set(
          "java.lang.System.currentTimeMillis",
          "java.lang.System.nanoTime",
          "java.lang.System.getenv",
          "java.lang.System.getProperty",
          "java.lang.Runtime.exec",
          "java.lang.ProcessBuilder.start",
          "java.util.UUID.randomUUID",
          "java.time.Clock.instant",
          "java.time.Clock.millis",
          FrameworkTypes.SecretValue,
          "java.net.URL.openConnection",
          "java.net.URL.openStream",
          "java.net.http.HttpClient.send",
          "java.net.http.HttpClient.sendAsync",
          "scala.io.Source.fromFile",
          "scala.io.Source.fromURL",
          "scala.io.Source.fromURI"
        )(fullName)

      def isDirectIoOwner(owner: String, name: String): Boolean =
        owner == "java.nio.file.Files" ||
          Set(
            "java.io.FileInputStream",
            "java.io.FileOutputStream",
            "java.io.FileReader",
            "java.io.FileWriter",
            "java.io.RandomAccessFile"
          )(owner) ||
          Set(
            "java.sql.Connection",
            "java.sql.Statement",
            "java.sql.PreparedStatement",
            "java.sql.CallableStatement",
            "java.sql.ResultSet"
          )(owner) ||
          (owner == "java.sql.DriverManager" && name == "getConnection") ||
          owner.startsWith("java.net.Socket") ||
          owner.startsWith("java.net.ServerSocket")

      def isRandomIo(owner: String, name: String): Boolean =
        Set("scala.util.Random", "java.util.Random", "java.security.SecureRandom")(owner) &&
          (name.startsWith("next") || name == "setSeed")

      def isFileMetadataIo(owner: String, name: String): Boolean =
        owner == "java.io.File" && Set(
          "canExecute",
          "canRead",
          "canWrite",
          "createNewFile",
          "delete",
          "deleteOnExit",
          "exists",
          "isDirectory",
          "isFile",
          "lastModified",
          "length",
          "list",
          "listFiles",
          "mkdir",
          "mkdirs",
          "renameTo",
          "setExecutable",
          "setLastModified",
          "setReadable",
          "setReadOnly",
          "setWritable"
        )(name)

      def isScalaProcessIo(owner: String, name: String): Boolean =
        owner.startsWith("scala.sys.process.ProcessBuilder") &&
          Set("!", "!!", "run", "lineStream", "lazyLines")(name)

      def isKnownSdkClientIo(owner: String, name: String): Boolean =
        isAwsSdkClient(owner) ||
          isStripeIo(owner, name) ||
          isResendIo(owner, name) ||
          isHttp4sClientIo(owner, name) ||
          (owner.startsWith("sttp.client") && name == "send") ||
          (owner == "marcel.llm.LlmClient" && name != "<init>") ||
          isRequestsIo(owner, name)

      def isAwsSdkClient(owner: String): Boolean =
        owner.startsWith("software.amazon.awssdk.services.") &&
          owner
            .split('.')
            .lastOption
            .exists(segment => segment.endsWith("Client") || segment.endsWith("AsyncClient"))

      def isStripeIo(owner: String, name: String): Boolean =
        owner.startsWith("com.stripe.") &&
          (owner.contains("StripeClient") || owner.contains(".model.")) &&
          Set("create", "retrieve", "update", "cancel", "confirm", "delete", "list", "search")(
            name
          )

      def isResendIo(owner: String, name: String): Boolean =
        owner.startsWith("com.resend.") && Set("send", "create", "remove", "update")(name)

      def isHttp4sClientIo(owner: String, name: String): Boolean =
        owner.startsWith("org.http4s.client.Client") &&
          Set("run", "fetch", "expect", "status", "successful")(name)

      def isRequestsIo(owner: String, name: String): Boolean =
        owner.startsWith("requests.") &&
          Set("get", "post", "put", "patch", "delete", "head", "options")(name)

      def directIoSelection(symbol: Symbol): Boolean =
        if symbol == Symbol.noSymbol then false
        else
          Set("scala.sys.package.env", "scala.sys.package.props", FrameworkTypes.SecretValue)(
            symbol.fullName.replace("$.", ".")
          )

      def overridesIn(method: DefDef, isHandlerClass: Symbol => Boolean): Boolean =
        method.symbol.allOverriddenSymbols.exists(overridden => isHandlerClass(overridden.owner))

      trait HandlerBoundary:
        def isCallback(method: DefDef): Boolean
        def suppliedRegistry(callback: DefDef): Set[Symbol]
        def isDirectIoCall(symbol: Symbol): Boolean
        def directIoFinding(use: DirectIoUse, symbol: Symbol): Finding
        def portCallFinding(
            port: String,
            isAsync: Boolean,
            isRootedInPorts: => Boolean
        ): Option[Finding]

      final class PortedBoundary(ports: TypeRepr) extends HandlerBoundary:
        private val callbackNames = Set(
          "handle",
          "execute",
          "prepare",
          "currentGuard",
          "onSucceeded",
          "onSkipped",
          "onTerminalFailure",
          "onNeedsManualReconciliation"
        )

        def isCallback(method: DefDef): Boolean =
          overridesIn(method, framework.isAnyMarkerClass(_, handlerMarkers)) ||
            callbackNames(method.name)

        def suppliedRegistry(callback: DefDef): Set[Symbol] =
          callback.termParamss
            .flatMap(_.params)
            .collect { case parameter if samePorts(parameter.tpt.tpe, ports) => parameter.symbol }
            .toSet

        def isDirectIoCall(symbol: Symbol): Boolean = directIo(symbol)

        def directIoFinding(use: DirectIoUse, symbol: Symbol): Finding =
          Finding(
            InspectionCode.DirectIoInHandler,
            s"direct IO ${use.verb} ${symbol.fullName} bypasses the supplied effects registry",
            use match
              case DirectIoUse.Call => Remedy.PortedCall
              case DirectIoUse.Access => Remedy.PortedAccess
          )

        def portCallFinding(
            port: String,
            isAsync: Boolean,
            isRootedInPorts: => Boolean
        ): Option[Finding] =
          if isAsync then
            Some(
              Finding(
                InspectionCode.EffectCallAsyncBoundary,
                s"$port escapes the synchronous handler invocation",
                Remedy.AsyncPort
              )
            )
          else
            Option.unless(isRootedInPorts)(
              Finding(
                InspectionCode.EffectPortReceiverBypass,
                s"$port is not called through this invocation's supplied effects registry",
                Remedy.PortReceiver
              )
            )

      object LiveQueryRunBoundary extends HandlerBoundary:
        def isCallback(method: DefDef): Boolean =
          overridesIn(method, framework.isClassDerivedFromAny(_, liveQueryHandlers))

        def suppliedRegistry(callback: DefDef): Set[Symbol] = Set.empty

        private def isAppTimeToday(symbol: Symbol): Boolean =
          symbol != Symbol.noSymbol &&
            symbol.name == "today" && AppDefinitions.symbolKey(
              symbol.owner
            ) == "marcel.core.AppTime"

        def isDirectIoCall(symbol: Symbol): Boolean = directIo(symbol) || isAppTimeToday(symbol)

        def directIoFinding(use: DirectIoUse, symbol: Symbol): Finding =
          Finding(
            InspectionCode.DirectIoInHandler,
            s"direct IO ${use.verb} ${symbol.fullName} in a live query's run",
            Remedy.LiveQuery
          )

        def portCallFinding(
            port: String,
            isAsync: Boolean,
            isRootedInPorts: => Boolean
        ): Option[Finding] =
          Some(
            Finding(
              InspectionCode.DirectIoInHandler,
              s"port call $port in a live query's run",
              Remedy.LiveQuery
            )
          )

      def handlerBoundary(definition: ClassDef): Option[HandlerBoundary] =
        if framework.isClassDerivedFromAny(definition.symbol, liveQueryHandlers) then
          Some(LiveQueryRunBoundary)
        else handlerPorts(definition).map(PortedBoundary(_))

      def inspectClass(definition: ClassDef, boundary: HandlerBoundary): Unit =
        val methods = definition.body.collect { case method: DefDef => method }
        val visited = mutable.Set.empty[(Symbol, Set[Symbol], Boolean)]

        def inspectMethod(
            method: DefDef,
            trustedSymbols: Set[Symbol],
            isInsideAsync: Boolean,
            callPath: List[Symbol]
        ): Unit =
          val visitKey = (method.symbol, trustedSymbols, isInsideAsync)
          if visited(visitKey) then return
          visited += visitKey
          val isInsideHandlerClass = Iterator
            .iterate(method.symbol.maybeOwner)(_.maybeOwner)
            .takeWhile(_.exists)
            .find(_.isClassDef)
            .contains(definition.symbol)
          method.rhs.foreach { body =>
            def rootedInPorts(tree: Tree, seen: Set[Symbol] = Set.empty): Boolean = tree match
              case ident: Ident if trustedSymbols(ident.symbol) => true
              case ident: Ident if immutableAliases.contains(ident.symbol) && !seen(ident.symbol) =>
                rootedInPorts(immutableAliases(ident.symbol), seen + ident.symbol)
              case Select(qualifier, _) => rootedInPorts(qualifier, seen)
              case Typed(expression, _) => rootedInPorts(expression, seen)
              case Inlined(_, _, expression) => rootedInPorts(expression, seen)
              case Block(_, expression) => rootedInPorts(expression, seen)
              case TypeApply(function, _) => rootedInPorts(function, seen)
              case Apply(function, Nil) => rootedInPorts(function, seen)
              case _ => false

            def immutableAliasSymbol(tree: Tree): Option[Symbol] = tree match
              case ident: Ident if immutableAliases.contains(ident.symbol) => Some(ident.symbol)
              case Select(qualifier, "apply") => immutableAliasSymbol(qualifier)
              case TypeApply(function, _) => immutableAliasSymbol(function)
              case Typed(expression, _) => immutableAliasSymbol(expression)
              case _ => None

            def immutableFunctionAlias(tree: Tree): Option[Tree] =
              immutableAliasSymbol(tree).flatMap(immutableAliases.get)

            var asyncDepth = if isInsideAsync then 1 else 0
            object checker extends TreeTraverser:
              private def traverseAsyncArgument(
                  tree: Tree,
                  owner: Symbol,
                  seen: Set[Symbol] = Set.empty
              ): Unit =
                immutableAliasSymbol(tree).filterNot(seen).foreach { symbol =>
                  immutableAliases
                    .get(symbol)
                    .foreach(alias => traverseAsyncArgument(alias, owner, seen + symbol))
                }
                traverseTree(tree)(owner)

              private def inspectWorkspaceCall(term: Term): Unit =
                tasty.methods.resolve(term).foreach { call =>
                  val target = call.method.symbol
                  val isExistingHandlerCall = term match
                    case _: Apply => isInsideHandlerClass && target.owner == definition.symbol
                    case _ => false
                  if !target.isClassConstructor &&
                    !call.invocation.receiver.exists(isEffectPortMethod(_, target)) &&
                    (isExistingHandlerCall || call.isStaticallyDispatched)
                  then
                    val trustedArguments = call.argumentsByParameter.collect {
                      case (parameter, argument) if rootedInPorts(argument) => parameter
                    }.toSet
                    val enclosingMethods = Iterator
                      .iterate(target.maybeOwner)(_.maybeOwner)
                      .takeWhile(_.exists)
                      .filter(_.isDefDef)
                      .toSet
                    val trustedCaptures =
                      trustedSymbols.filter(symbol => enclosingMethods(symbol.owner))
                    inspectMethod(
                      call.method,
                      trustedArguments ++ trustedCaptures,
                      asyncDepth > 0,
                      target :: callPath
                    )
                }

              private def inspectTerm(term: Term): Unit = term match
                case selection: Select
                    if isEffectPortMethod(selection.qualifier, selection.symbol) =>
                  boundary
                    .portCallFinding(
                      selection.name,
                      asyncDepth > 0,
                      rootedInPorts(selection.qualifier)
                    )
                    .foreach(add(selection, _, selection.symbol :: callPath))
                case application: Apply if boundary.isDirectIoCall(calledSymbol(application.fun)) =>
                  val target = calledSymbol(application.fun)
                  add(
                    application,
                    boundary.directIoFinding(DirectIoUse.Call, target),
                    target :: callPath
                  )
                case selection: Select if directIoSelection(selection.symbol) =>
                  val target = selection.symbol
                  add(
                    selection,
                    boundary.directIoFinding(DirectIoUse.Access, target),
                    target :: callPath
                  )
                case _ => inspectWorkspaceCall(term)

              override def traverseTree(tree: Tree)(owner: Symbol): Unit =
                tree match
                  case Apply(function, arguments) if asyncBoundary(function) =>
                    traverseTree(function)(owner)
                    asyncDepth += 1
                    try arguments.foreach(argument => traverseAsyncArgument(argument, owner))
                    finally asyncDepth -= 1
                  case Apply(function, arguments)
                      if asyncDepth > 0 && immutableFunctionAlias(function).nonEmpty =>
                    immutableFunctionAlias(function).foreach(alias => traverseTree(alias)(owner))
                    arguments.foreach(argument => traverseTree(argument)(owner))
                    traverseTree(function)(owner)
                  case local: DefDef
                      if !local.symbol.isAnonymousFunction && local.symbol.owner.isDefDef =>
                    ()
                  case term: Term =>
                    inspectTerm(term)
                    super.traverseTree(tree)(owner)
                  case _ => super.traverseTree(tree)(owner)

            checker.traverseTree(body)(method.symbol)
          }

        methods
          .filter(boundary.isCallback)
          .foreach(callback =>
            inspectMethod(
              callback,
              boundary.suppliedRegistry(callback),
              isInsideAsync = false,
              callPath = List(callback.symbol)
            )
          )

      tasty.trees.foreach { ast =>
        object immutableAliasCollector extends TreeTraverser:
          override def traverseTree(tree: Tree)(owner: Symbol): Unit =
            tree match
              case value: ValDef
                  if !value.symbol.flags.is(Flags.Mutable) &&
                    !value.symbol.flags.is(Flags.Lazy) =>
                value.rhs.foreach(rhs => immutableAliases.update(value.symbol, rhs))
              case _ => ()
            super.traverseTree(tree)(owner)
        immutableAliasCollector.traverseTree(ast)(Symbol.spliceOwner)
      }

      tasty.trees.foreach { ast =>
        object secretOriginCollector extends TreeTraverser:
          override def traverseTree(tree: Tree)(owner: Symbol): Unit =
            tree match
              case matched: Match if containsSecretResolution(matched.scrutinee) =>
                matched.cases.foreach { branch =>
                  object bindCollector extends TreeTraverser:
                    override def traverseTree(pattern: Tree)(patternOwner: Symbol): Unit =
                      pattern match
                        case bind: Bind => secretOrigins.update(bind.symbol, matched.scrutinee)
                        case _ => ()
                      super.traverseTree(pattern)(patternOwner)
                  bindCollector.traverseTree(branch.pattern)(owner)
                }
              case _ => ()
            super.traverseTree(tree)(owner)
        secretOriginCollector.traverseTree(ast)(Symbol.spliceOwner)

        object traverser extends TreeTraverser:
          override def traverseTree(tree: Tree)(owner: Symbol): Unit =
            tree match
              case application: Apply
                  if constructsAsyncWork(application) &&
                    application.args.exists(containsSecretResolution) =>
                add(
                  application,
                  Finding(
                    InspectionCode.AsyncSecretCapture,
                    "an EffectRequested or JobRequested constructor receives a resolved operational secret",
                    Remedy.AsyncSecretCapture
                  )
                )
              case definition: ClassDef =>
                handlerBoundary(definition).foreach(inspectClass(definition, _))
              case _ => ()
            super.traverseTree(tree)(owner)
        traverser.traverseTree(ast)(Symbol.spliceOwner)
      }

      Diagnostic.inSiteOrder(
        issues.toList
          .distinctBy { case (diagnostic, remedy) =>
            (diagnostic.code, diagnostic.source, remedy)
          }
          .map(_._1)
      )
