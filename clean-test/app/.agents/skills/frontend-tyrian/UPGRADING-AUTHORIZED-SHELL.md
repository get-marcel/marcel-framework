# Upgrade direct shell consumers to framework 59

Use this guide when a custom shell `view` override or developer fixture reads
removed shell state. Ordinary typed page views and updates keep their signatures.

1. Remove `MarcelTyrianApp.AuthState` imports and `model.auth` matches. Read
   `model.hasConfirmedView` to distinguish pending server validation, then
   `model.actor` to distinguish an admitted user from an anonymous viewer.
2. Rename read-only `model.snapshotArrived` to `model.hasConfirmedView`, and
   `model.slicesInFlight` to `model.hydratingCovers` where instrumentation needs it.
3. Remove reads and writes of `model.cursor` and direct construction or mutation
   of synchronization state. The framework owns data, viewer and authorization
   together. App code owns `page` and `appState`; use typed page effects for
   commands, navigation and logout.
4. Remove custom startup `/__marcel/auth/me` requests used to open generated
   pages. The shell opens them after the authorized server view arrives. Keep
   native authentication endpoints for their own credential flows.
5. Build the app and exercise its cold startup, authenticated page and logout.
   A stored user ID or historical cache never proves current admission.
