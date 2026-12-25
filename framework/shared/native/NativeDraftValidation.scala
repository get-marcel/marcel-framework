package marcel.native

private[marcel] object NativeDraftValidation:
  def shouldRetainCurrent[E, A](
      current: Either[E, Option[A]],
      observed: Either[E, Option[A]]
  ): Boolean =
    (current, observed) match
      case (Right(value), Right(next)) => value == next
      case (Left(_), Right(None)) => true
      case _ => false
