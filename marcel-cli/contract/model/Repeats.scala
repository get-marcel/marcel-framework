package marcel.cli.contract.model

private[cli] object Repeats:
  /** Every item whose key an earlier item already has, in order. */
  def of[A, K](items: List[A])(key: A => K): List[A] =
    items
      .foldLeft((Set.empty[K], List.empty[A])) {
        case ((seenKeys, repeated), item) if seenKeys(key(item)) => (seenKeys, item :: repeated)
        case ((seenKeys, repeated), item) => (seenKeys + key(item), repeated)
      }
      ._2
      .reverse
