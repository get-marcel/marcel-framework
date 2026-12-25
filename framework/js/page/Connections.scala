package marcel.page

import marcel.core.*

/** The live "who is connected right now" view handed to pages. A page reads it through the shell
  * accessor `App.connections`:
  *
  * ```scala
  * if App.connections.isOnline(player.id) then span(cls := "dot online")() else Html.empty
  * ```
  *
  * This is transport truth, never event-log data — the app writes nothing about connection state,
  * it only reads here (and mints/announces a `PresenceSecret` at join). Mirrors the backend
  * `marcel.effects.Connections.isOnline`.
  */
final class Connections private[marcel] (onlineSet: Set[String]):
  /** Is this subject (an app identity `RefTo`, e.g. a `Player`) currently connected — as seen by
    * the current viewer? Only subjects this connection is authorized to see ever appear here (the
    * server scopes presence frames by the same read policy the commits stream already runs), so a
    * page can call it freely without leaking presence of rows it can't see.
    */
  def isOnline[E](subject: RefTo[E]): Boolean = onlineSet.contains(subject.value)

  /** The full set of currently-online subject ids visible to this viewer. */
  def online: Set[String] = onlineSet
