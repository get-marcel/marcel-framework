package marcel.cli.inspection.tasty

import scala.quoted.Quotes

/** Read-only TASTy tree searches, visiting each node before its children. */
private[cli] object TreeSearch:

  def collect[A](using
      quotes: Quotes
  )(tree: quotes.reflect.Tree)(pick: quotes.reflect.Tree => List[A]): List[A] =
    collectPruned(tree)(_ => true)(pick)

  /** Like [[collect]], entering a node's children only when `shouldDescend`. */
  def collectPruned[A](using
      quotes: Quotes
  )(tree: quotes.reflect.Tree)(
      shouldDescend: quotes.reflect.Tree => Boolean
  )(pick: quotes.reflect.Tree => List[A]): List[A] =
    fold(tree, quotes.reflect.Symbol.spliceOwner, shouldDescend, (node, _) => pick(node))

  /** Like [[collect]], with each node's owner; the root's is `rootOwner`. */
  def collectWithOwner[A](using
      quotes: Quotes
  )(tree: quotes.reflect.Tree, rootOwner: quotes.reflect.Symbol)(
      pick: (quotes.reflect.Tree, quotes.reflect.Symbol) => List[A]
  ): List[A] =
    fold(tree, rootOwner, _ => true, pick)

  private def fold[A](using
      quotes: Quotes
  )(
      tree: quotes.reflect.Tree,
      rootOwner: quotes.reflect.Symbol,
      shouldDescend: quotes.reflect.Tree => Boolean,
      pick: (quotes.reflect.Tree, quotes.reflect.Symbol) => List[A]
  ): List[A] =
    import quotes.reflect.*
    val accumulator = new TreeAccumulator[List[A]]:
      def foldTree(found: List[A], node: Tree)(owner: Symbol): List[A] =
        val withNode = pick(node, owner).reverse ++ found
        if shouldDescend(node) then foldOverTree(withNode, node)(owner) else withNode
    accumulator.foldTree(Nil, tree)(rootOwner).reverse

  def hasMatch(using
      quotes: Quotes
  )(tree: quotes.reflect.Tree)(predicate: quotes.reflect.Tree => Boolean): Boolean =
    import quotes.reflect.*
    val accumulator = new TreeAccumulator[Boolean]:
      def foldTree(found: Boolean, node: Tree)(owner: Symbol): Boolean =
        found || predicate(node) || foldOverTree(false, node)(owner)
    accumulator.foldTree(false, tree)(tree.symbol)

  def hasCall(using
      quotes: Quotes
  )(tree: quotes.reflect.Tree)(predicate: FrameworkCall[quotes.type] => Boolean): Boolean =
    import quotes.reflect.*
    hasMatch(tree) {
      case node: Term => FrameworkCall.of(node).exists(predicate)
      case _ => false
    }

  /** One value per source offset, the first visited, in source order. */
  def inSourceOrder[A](using
      quotes: Quotes
  )(tree: quotes.reflect.Tree)(pick: quotes.reflect.Tree => Option[A]): List[A] =
    collect(tree)(node => pick(node).map(node.pos.start -> _).toList)
      .distinctBy(_._1)
      .sortBy(_._1)
      .map(_._2)
