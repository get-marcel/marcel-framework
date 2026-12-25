package marcel.cli.inspection.tasty

import scala.annotation.tailrec
import scala.collection.immutable.Queue
import scala.quoted.Quotes

/** Resolves calls against method bodies in this platform's workspace. */
private[cli] final class WorkspaceMethods[Q <: Quotes & Singleton](using val quotes: Q)(
    members: List[AppDefinition[quotes.reflect.ValOrDefDef]]
):
  import quotes.reflect.*

  private val methodsBySymbol = members.collect {
    case AppDefinition(method: DefDef, _, _)
        if method.rhs.nonEmpty && !method.symbol.isAnonymousFunction =>
      method.symbol -> method
  }.toMap

  private def hasExactClass(symbol: Symbol): Boolean =
    symbol.flags.is(Flags.Final) || symbol.flags.is(Flags.Module)

  final case class Call(method: DefDef, invocation: FrameworkCall[quotes.type]):
    def argumentsByParameter: List[(Symbol, Term)] =
      method.termParamss.flatMap(_.params).flatMap { parameter =>
        invocation.argumentFor(parameter.symbol).map(parameter.symbol -> _)
      }

    /** A concrete declaration alone may still be overridden on a virtual call. */
    def isStaticallyDispatched: Boolean =
      val target = method.symbol
      val owner = target.owner
      target.flags.is(Flags.Final) ||
      (target.flags.is(Flags.Private) && target.privateWithin.isEmpty) ||
      hasExactClass(owner) || !owner.isClassDef ||
      invocation.receiver.exists {
        case Super(qualifier, _) => !qualifier.tpe.typeSymbol.flags.is(Flags.Trait)
        case receiver =>
          receiver.tpe.widenTermRefByName.dealias.classSymbol.filter(hasExactClass).exists { cls =>
            cls.methodMember(target.name).contains(target)
          }
      }

  /** The body named by a complete call, including a parameterless method selection. */
  def resolve(term: Term): Option[Call] =
    for
      method <- methodsBySymbol.get(term.symbol)
      invocation <- FrameworkCall.of(term)
      if invocation.hasAllArgumentLists
    yield Call(method, invocation)

  /** Includes root bodies. Calls inside pruned subtrees do not add reachable bodies. */
  def reachableNodes(roots: List[DefDef])(shouldDescend: Tree => Boolean): List[Tree] =
    @tailrec
    def walk(
        pending: Queue[DefDef],
        reached: Set[Symbol],
        nodes: List[Tree]
    ): List[Tree] =
      pending.dequeueOption match
        case None => nodes.reverse
        case Some((method, rest)) =>
          val methodNodes =
            method.rhs.toList.flatMap(TreeSearch.collectPruned(_)(shouldDescend)(List(_)))
          val callees = methodNodes
            .collect { case term: Term => term }
            .flatMap(resolve)
            .map(_.method)
            .distinctBy(_.symbol)
            .filterNot(callee => reached(callee.symbol))
          walk(
            rest.enqueueAll(callees),
            reached ++ callees.map(_.symbol),
            methodNodes.reverse ::: nodes
          )
    walk(Queue.from(roots), roots.map(_.symbol).toSet, Nil)
