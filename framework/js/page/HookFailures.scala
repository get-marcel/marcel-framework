package marcel.page

private[marcel] object HookFailures:

  private var listener: Option[(String, Throwable) => Unit] = None

  def report(hookName: String, failure: Throwable): Unit = listener match
    case Some(deliver) => deliver(hookName, failure)
    case None => System.err.println(s"$hookName threw: $failure")

  def listen(deliver: (String, Throwable) => Unit): Unit = listener = Some(deliver)
