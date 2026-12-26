package app

// Import marcel.codec.* and marcel.events.* with the first AppEvent.

// Use an AppEvent when something happened in the domain and the follow-up work
// should be handled asynchronously through one or more EventHandlers.
// The runtime persists Event.AppEventProduced, enqueues durable __marcel.EventHandling work,
// and dispatches the matching EventHandler registered in AppMain.eventHandlers.
//
// Prefer AppEvent for domain workflows: "user registered", "report requested",
// "invoice paid", "sync requested". Prefer EffectRequested for an outbound call unsafe to
// re-fire (email, webhook delivery, charge). Use JobRequested only as an advanced escape
// hatch for explicit app-owned durable background work.

// Placeholder so the file compiles before any app event exists. Drop once
// you add the first `case class XxxRequested extends AppEvent`.
private object Events
