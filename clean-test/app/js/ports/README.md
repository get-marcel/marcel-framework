# Ports

The other escape hatch out of page code, for imperative work that owns no DOM of its own —
clipboard, geolocation, notifications. Everywhere else under `js/` sees only Scala values, and
`marcel app verify` enforces that.

A port is one object, which is both the declaration a page names and the handler that runs; nothing
registers it. `object <Name>Port extends RequestPort[Command, Reply]` for one call answered by one
typed reply, or `extends SubscriptionPort[<Name>Event]` for a source whose lifetime is the
subscription.
Failures the page must act on are cases of the reply or event type, never thrown. Anything the
object adds of its own must be `private` or `protected`.

Read the `js-integration` skill before adding one.
