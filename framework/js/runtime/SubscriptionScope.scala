package marcel.runtime

import tyrian.Sub

// Tyrian reconciles subscriptions by leaf identity alone.
private[marcel] object SubscriptionScope:
  def namespace[F[_], Msg](prefix: String, subscription: Sub[F, Msg]): Sub[F, Msg] =
    subscription match
      case Sub.None => Sub.None
      case Sub.Combine(left, right) =>
        Sub.Combine(namespace(prefix, left), namespace(prefix, right))
      case Sub.Batch(subscriptions) =>
        Sub.Batch(subscriptions.map(namespace(prefix, _)))
      case Sub.Observe(id, observable, toMsg) =>
        Sub.Observe(s"$prefix/$id", observable, toMsg)
