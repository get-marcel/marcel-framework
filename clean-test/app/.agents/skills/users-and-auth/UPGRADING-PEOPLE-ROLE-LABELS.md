# People role labels in framework 115.0.0

The People page now shows each role by its label in the app's language. The
compiler reports the `EnumCopy` the `AppScope` enum now needs; follow its
message. One step is not a compile error: if the app has its own
`web/auth-people.js`, update it to the new `GET /__marcel/auth/api/people`
payload. Each entry's `roles` and the directory's `assignableRoles` are now
lists of `{ "scope": ..., "label": ... }` instead of scope strings. Show
`label`, and send `scope` in every request: invitations, role changes and
restorations still take scope strings.

Verify that the People page lists roles by their translated labels and that
inviting someone with a role grants that role. Keep
`.studio/app-contract.json` unchanged.
