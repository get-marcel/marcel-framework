package marcel.runtime

// displayDb syncs this before any page view or update reads it.
private[marcel] object PresenceRuntime:
  private var _current: Set[String] = Set.empty
  def sync(online: Set[String]): Unit = _current = online
  def current: Set[String] = _current
